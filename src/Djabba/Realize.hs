-- | Realizing cells into blobs by driving inferior agents.
module Djabba.Realize
  ( Env (..)
  , Realized (..)
  , realize
  , claudeRunner
  ) where

import Control.Exception (finally)
import Control.Monad (void, when)
import Data.Aeson (ToJSON (..), object, (.=))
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
realize env@Env {..} force uuid = do
  g <- cellGraph envConn Dependencies uuid
  if
    | null (cgOrder g) -> pure (Left ("no such cell: " <> UUID.toText uuid))
    | cyc : _ <- cgCycles g ->
        pure (Left ("dependency cycle: " <> T.intercalate ", " (map UUID.toText cyc)))
    | otherwise -> do
        when force (void (withTx envConn (invalidateCell envConn envActor uuid)))
        go [] (map cellUuid (cgOrder g)) `finally` void (writeLock envConn (lockPath envYaml))
  where
    go acc [] = pure (Right (reverse acc))
    go acc (u : us) =
      getCellOrFail envConn u >>= \c -> case cellBlob c of
        Just h -> go (Realized u (cellName c) h False : acc) us
        Nothing ->
          realizeOne env c >>= \case
            Left e -> pure (Left ("realizing " <> UUID.toText u <> " (" <> cellName c <> "): " <> e))
            Right h -> go (Realized u (cellName c) h True : acc) us

-- | Spawn one inferior agent for one cell whose dependencies are realized.
realizeOne :: Env -> Cell -> IO (Either Text Hash)
realizeOne Env {..} cell = do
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
        (_, Just src) -> commit uuid src
      closeSession envConn envActor token (either ("failed: " <>) (("realized " <>) . unHash) result)
      pure result
  where
    -- Compile the would-be blob (a no-op if the hermetic MCP's `submit`
    -- already did), then record it.
    commit uuid src =
      buildResolver envConn uuid >>= \case
        Left e -> pure (Left e)
        Right (c, _, res) -> case assemble (cellContentType c) res src of
          Left e -> pure (Left e)
          Right Assembled {..} ->
            checkCandidate envLog envConn envBuild asmMediaType (TE.encodeUtf8 asmContent) asmChildren >>= \case
              Left e -> pure (Left ("does not compile: " <> e))
              Right checked -> store uuid src checked

    -- Re-validate against the current state and record the blob, in one
    -- transaction. If anything changed while the agent ran or the code was
    -- compiled, discard.
    store uuid src checked = withTxE envConn $ do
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
                            setCellOutput envConn envActor uuid h
                            pure (Right h)

-- | The real runner: a locked-down Claude Code process.
claudeRunner :: InferiorConfig -> FilePath -> Build -> Text -> Text -> IO InferiorResult
claudeRunner cfg dbPath build token =
  runInferior cfg dbPath hermeticArgs token hermeticToolNames inferiorSystemPrompt
  where
    hermeticArgs =
      ["--dist", buildDist build] ++ concat [["--ghc-package", T.unpack pkg] | pkg <- buildGhcPackages build]
