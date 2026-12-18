-- | Realizing cells into blobs by driving inferior agents.
module Djabba.Realize
  ( Env (..)
  , Realized (..)
  , realize
  , realizeRoot
  , adopt
  , claudeRunner
  ) where

import Control.Exception (finally)
import Control.Monad (void, when)
import Data.Aeson (ToJSON (..), object, (.=))
import Data.List (nub)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.UUID (UUID)
import Data.UUID qualified as UUID
import Djabba.Codegen
import Djabba.Compile
import Djabba.Blob
import Djabba.DB
import Djabba.Graph
import Djabba.Hermetic
import Djabba.Inferior
import Djabba.Types
import Djabba.Yaml (lockPath, writeLock)

data Env = Env
  { envConn :: Conn
  , envRunInferior :: Text -> Text -> IO InferiorResult
  -- ^ Run an inferior agent given a hermetic session token and the prompt.
  -- Normally 'Djabba.Inferior.runInferior'; tests substitute a fake.
  , envBuild :: Build
  -- ^ Where and how blobs are compiled.
  , envYaml :: FilePath
  -- ^ Where @export@ and @import@ keep the cells by default.
  , envActor :: Actor
  , envLog :: Text -> IO ()
  , envProgress :: Int -> Int -> Text -> IO ()
  -- ^ Told how many cells are realized, of how many, as a realization
  -- goes (and likewise the steps of a compile). The host MCP passes these
  -- on to a client that asked for progress.
  }

data Realized = Realized
  { rCell :: UUID
  , rName :: Text
  , rHash :: Hash
  , rFresh :: Bool
  -- ^ False if it was already realized.
  }

instance ToJSON Realized where
  toJSON Realized {..} = object ["uuid" .= rCell, "name" .= rName, "hash" .= rHash, "freshly_realized" .= rFresh]

-- | Realize a cell and, first, every unrealized cell it depends on, in
-- topological order. With @force@, the target cell is re-realized even if
-- it already has an output (its dependents are invalidated). Afterwards,
-- even on failure, the lock file beside 'envYaml' is rewritten to list the
-- output hash of every realized cell.
realize :: Env -> Bool -> UUID -> IO (Either Text [Realized])
realize env@Env {..} force uuid =
  closure env uuid >>= \case
    Left e -> pure (Left e)
    Right order -> do
      when force (void (withTx envConn (invalidateCell envConn envActor uuid)))
      realizeAll env order

-- | A cell and all it depends on, dependencies first.
closure :: Env -> UUID -> IO (Either Text [UUID])
closure Env {..} uuid = do
  g <- cellGraph envConn Dependencies uuid
  pure $
    if
      | null (cgOrder g) -> Left ("no such cell: " <> UUID.toText uuid)
      | cyc : _ <- cgCycles g -> Left ("dependency cycle: " <> T.intercalate ", " (map UUID.toText cyc))
      | otherwise -> Right (map cellUuid (cgOrder g))

-- | Realize those of the cells that are not realized, in the order given
-- (dependencies first), then rewrite the lock file. Progress is reported
-- as the count of the cells that are realized: once at the start, and
-- again as each one is.
realizeAll :: Env -> [UUID] -> IO (Either Text [Realized])
realizeAll env@Env {..} order = do
  already <- length . filter (isJust . (>>= cellBlob)) <$> mapM (getCell envConn) order
  report already Nothing
  go already [] order `finally` void (writeLock envConn (lockPath envYaml))
  where
    total = length order
    report n mname =
      envProgress n total $
        T.pack (show n) <> " of " <> T.pack (show total) <> " realised" <> maybe "" (": " <>) mname
    go _ acc [] = pure (Right (reverse acc))
    go n acc (u : us) =
      getCellOrFail envConn u >>= \c -> case cellBlob c of
        Just h -> go n (Realized u (cellName c) h False : acc) us
        Nothing ->
          realizeOne env c >>= \case
            Left e -> do
              envLog ("failed " <> UUID.toText u <> " (" <> cellName c <> ")")
              pure (Left ("realizing " <> UUID.toText u <> " (" <> cellName c <> "): " <> e))
            Right h -> do
              envLog ("realized " <> UUID.toText u <> " (" <> cellName c <> ") -> " <> unHash h)
              report (n + 1) (Just (cellName c))
              go (n + 1) (Realized u (cellName c) h True : acc) us

-- | Realize every cell a root records, with all they depend on, one cell
-- at a time, and then point the root at the cells' current outputs. If
-- any cell fails the root is left as it was (cells realized before the
-- failure stay realized).
--
-- The root comes to hold exactly its cells' outputs, so a root that also
-- holds blobs given to it directly is refused rather than lose them.
realizeRoot :: Env -> Text -> IO (Either Text (Root, [Realized]))
realizeRoot env@Env {..} name =
  getRoot envConn name >>= \case
    Nothing -> pure (Left ("no such root: " <> name))
    Just root
      | null (rootCells root) -> pure (Left ("root " <> name <> " records no cells; give set_root its cells first"))
      | length (rootBlobs root) > length (rootCells root) ->
          pure (Left ("root " <> name <> " holds blobs besides its cells' outputs; repoint it with set_root"))
      | otherwise ->
          -- One order for all the root's cells, so that progress counts
          -- every cell once. Each closure has dependencies first, and so
          -- does their concatenation with repeats dropped.
          fmap (nub . concat) . sequence <$> mapM (closure env) (rootCells root) >>= \case
            Left e -> pure (Left e)
            Right order ->
              realizeAll env order >>= \case
                Left e -> pure (Left e)
                Right rs ->
                  setRoot envConn envActor name (rootCells root) [] >>= \case
                    Left e -> pure (Left e)
                    Right root' -> do
                      envLog ("root " <> name <> " -> " <> T.intercalate ", " (map unHash (rootBlobs root')))
                      pure (Right (root', rs))

-- | Spawn one inferior agent for one cell whose dependencies are realized.
realizeOne :: Env -> Cell -> IO (Either Text Hash)
realizeOne env@Env {..} cell = do
  let uuid = cellUuid cell
  envLog ("realizing " <> UUID.toText uuid <> " (" <> cellName cell <> ")")
  token <- createSession envConn envActor uuid
  taskPrompt envConn envBuild token >>= \case
    Left e -> do
      closeSession envConn envActor token ("failed: " <> e)
      pure (Left e)
    Right prompt -> do
      res <- envRunInferior token prompt
      sess <- getSession envConn token
      result <- case (irExit res, sess >>= sessSubmission) of
        (Nothing, _) -> pure (Left "inferior agent timed out")
        (_, Nothing) ->
          pure . Left $
            "inferior agent finished without an accepted submission ("
              <> T.pack (show (irExit res))
              <> ")\nstdout: "
              <> T.takeEnd 2000 (irStdout res)
              <> "\nstderr: "
              <> T.takeEnd 2000 (irStderr res)
        (_, Just src) -> commitSource env cell src
      closeSession envConn envActor token (either ("failed: " <>) (("realized " <>) . unHash . fst) result)
      pure (fst <$> result)

-- | Give a cell its output from source written elsewhere, with no
-- inferior agent: for code that already exists. The source is treated as
-- an agent's submission is (see 'assemble'), and must compile. If the cell
-- had another output, its dependents lose theirs. Returns the blob's hash
-- and the cells that lost their output. The lock file is rewritten.
adopt :: Env -> UUID -> Text -> IO (Either Text (Hash, [UUID]))
adopt env@Env {..} uuid src =
  getCell envConn uuid >>= \case
    Nothing -> pure (Left ("no such cell: " <> UUID.toText uuid))
    Just cell -> do
      r <- commitSource env cell src `finally` void (writeLock envConn (lockPath envYaml))
      case r of
        Left _ -> pure ()
        Right (h, _) -> envLog ("adopted " <> UUID.toText uuid <> " (" <> cellName cell <> ") -> " <> unHash h)
      pure r

-- | Turn a declaration's source into the cell's output blob: assemble it,
-- compile the would-be blob (a no-op if the hermetic MCP's @submit@
-- already did), then record it. The cell is as it was read before the
-- source was written; if it has changed since, the source is discarded.
-- Also returns the dependents that lost their output, which they do when
-- the cell had a different one.
commitSource :: Env -> Cell -> Text -> IO (Either Text (Hash, [UUID]))
commitSource Env {..} cell src =
  buildResolver envConn uuid >>= \case
    Left e -> pure (Left e)
    Right (c, _, res) -> case assemble (cellContentType c) res src of
      Left e -> pure (Left e)
      Right Assembled {..} ->
        checkCandidate envLog envConn envBuild asmMediaType (TE.encodeUtf8 asmContent) asmChildren >>= \case
          Left e -> pure (Left ("does not compile: " <> e))
          Right checked -> store checked
  where
    uuid = cellUuid cell
    -- Re-validate against the current state and record the blob, in one
    -- transaction. If anything changed while the code was written or
    -- compiled, discard.
    store checked = withTxE envConn $ do
      now <- getCell envConn uuid
      case now of
        Nothing -> pure (Left "cell was deleted during realization")
        Just c
          | cellUpdatedAt c /= cellUpdatedAt cell -> pure (Left "cell changed during realization; try again")
          | otherwise ->
              buildResolver envConn uuid >>= \case
                Left e -> pure (Left e)
                Right (_, _, res) -> case assemble (cellContentType c) res src of
                  Left e -> pure (Left e)
                  Right Assembled {..}
                    | hashBytes (TE.encodeUtf8 asmContent) /= checked ->
                        pure (Left "dependencies changed during realization; try again")
                    | otherwise ->
                        putBlob envConn envActor asmMediaType (TE.encodeUtf8 asmContent) asmChildren >>= \case
                          Left e -> pure (Left e)
                          Right h -> do
                            lost <-
                              if maybe False (/= h) (cellBlob c)
                                then filter (/= uuid) <$> invalidateCell envConn envActor uuid
                                else pure []
                            setCellOutput envConn envActor uuid h
                            pure (Right (h, lost))

-- | The real runner: a locked-down Claude Code process.
claudeRunner :: InferiorConfig -> FilePath -> Build -> Text -> Text -> IO InferiorResult
claudeRunner cfg dbPath build token =
  runInferior cfg dbPath hermeticArgs token hermeticToolNames inferiorSystemPrompt
  where
    hermeticArgs =
      ["--dist", buildDist build]
        ++ concat [["--ghc-package", T.unpack pkg] | pkg <- buildGhcPackages build]
        ++ concat [["--ghc-package-env", file] | Just file <- [buildGhcPackageEnv build]]
