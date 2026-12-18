-- | The hermetic MCP: the only window an inferior agent has onto djabba.
--
-- It is bound to one session (one cell to implement). Everything it shows is
-- restricted to that cell's dependency closure (and the asset blobs those
-- cells name), with cell references translated from UUIDs to blob hashes.
-- It cannot see or touch roots, other cells, or the audit log, and its only
-- write is recording a submission against its own session.
module Djabba.Hermetic
  ( hermeticTools
  , hermeticToolNames
  , hermeticInstructions
  , inferiorSystemPrompt
  , taskPrompt
  , buildResolver
  , runHermetic
  ) where

import Control.Monad (forM)
import Data.Aeson (Value, object, (.=))
import Data.Aeson.Encode.Pretty qualified as AP
import Data.ByteString.Lazy qualified as BL
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import Data.UUID (UUID)
import Data.UUID qualified as UUID
import Djabba.Codegen
import Djabba.Compile
import Djabba.DB
import Djabba.MCP
import Djabba.Refs
import Djabba.Types
import System.IO (stderr)

-- | Everything the inferior agent may see for a task cell.
data Scope = Scope
  { scTask :: Cell
  , scDeps :: [Cell]
  -- ^ The transitive dependencies (realized), excluding the task.
  , scResolver :: Resolver
  }

-- | Build the resolver for a cell: every transitive dependency must be
-- realized.
buildResolver :: Conn -> UUID -> IO (Either Text (Cell, [Cell], Resolver))
buildResolver conn uuid =
  getCell conn uuid >>= \case
    Nothing -> pure (Left ("no such cell: " <> UUID.toText uuid))
    Just task -> do
      closure <- filter (/= uuid) <$> dependencyClosure conn uuid
      deps <- catMaybes <$> mapM (getCell conn) closure
      let unrealized = [c | c <- deps, cellBlob c == Nothing]
      if not (null unrealized)
        then
          pure . Left $
            "dependencies not realized yet: "
              <> T.intercalate ", " [UUID.toText (cellUuid c) <> " (" <> cellName c <> ")" | c <- unrealized]
        else do
          assets <- concat <$> mapM (cellAssets conn) (uuid : closure)
          let outputs = [h | Just h <- map cellBlob deps]
          allowed <- blobClosure conn (outputs ++ assets)
          pure . Right $
            ( task
            , deps
            , Resolver
                { resUuidToHash = Map.fromList [(cellUuid c, h) | c <- deps, Just h <- [cellBlob c]]
                , resAllowedHashes = allowed
                }
            )

loadScope :: Conn -> Text -> IO (Either Text Scope)
loadScope conn token =
  getSession conn token >>= \case
    Nothing -> pure (Left "unknown session")
    Just s
      | sessClosed s -> pure (Left "this session is closed")
      | otherwise ->
          fmap (\(t, d, r) -> Scope t d r) <$> buildResolver conn (sessCell s)

-- | Metadata of a cell with its references translated to hashes.
translatedCell :: Resolver -> Cell -> Either Text Value
translatedCell res c = do
  let lang = contentTypeLang (cellContentType c)
  desc <- translateText lang res (cellDescription c)
  attrs <- translateAttrs lang res (cellAttributes c)
  pure $
    object
      [ "uuid" .= cellUuid c
      , "hash" .= cellBlob c
      , "name" .= cellName c
      , "content_type" .= cellContentType c
      , "kind" .= contentTypeKind (cellContentType c)
      , "identifier" .= contentTypeIdentifier (cellContentType c)
      , "reference_as" .= referenceAs c
      , "description" .= desc
      , "attributes" .= attrs
      ]

referenceAs :: Cell -> Maybe Text
referenceAs c = case cellBlob c of
  Nothing -> Nothing
  Just (Hash h) -> Just $ case contentTypeLang (cellContentType c) of
    Css -> "C_" <> h
    _ -> "M_" <> h <> "." <> contentTypeIdentifier (cellContentType c)

briefCell :: Cell -> Value
briefCell c =
  object
    [ "uuid" .= cellUuid c
    , "hash" .= cellBlob c
    , "name" .= cellName c
    , "content_type" .= cellContentType c
    , "reference_as" .= referenceAs c
    ]

taskView :: Conn -> Build -> Scope -> IO (Either Text Value)
taskView conn build Scope {..} = do
  direct <- cellDirectRefs conn (cellUuid scTask)
  assets <- cellAssets conn (cellUuid scTask)
  assetInfo <- forM assets $ \h -> do
    mb <- getBlob conn h
    pure $ object ["hash" .= h, "media_type" .= fmap blobMediaType mb, "size" .= fmap blobSize mb]
  pure $ do
    task <- translatedCell scResolver scTask
    pure $
      object $
        [ "task" .= task
        , "direct_dependencies" .= [briefCell c | c <- scDeps, cellUuid c `elem` direct]
        , "transitive_dependencies" .= [briefCell c | c <- scDeps, cellUuid c `notElem` direct]
        , "assets" .= assetInfo
        , "how_to_write_it" .= languageGuide (cellContentType scTask)
        ]
          ++ [ "haskell_packages" .= buildGhcPackages build
             | contentTypeLang (cellContentType scTask) == Haskell
             ]

-- | Parse an id given by the agent: a UUID, a hash, or a reference such as
-- @M_<hash>.x@, @M_<uuid_underscored>@, @C_<hash>@.
parseId :: Text -> Maybe Target
parseId raw =
  case refTargets (scanRefs ["M_", "C_"] (T.strip raw)) of
    [t] -> Just t
    _ -> Nothing

lookupInScope :: Conn -> Scope -> Text -> IO (Either Text (Either Cell Blob))
lookupInScope conn Scope {..} raw = case parseId raw of
  Nothing -> pure (Left ("not a UUID, hash or M_/C_ reference: " <> raw))
  Just (TUuid u)
    | u == cellUuid scTask -> pure (Right (Left scTask))
    | otherwise -> case [c | c <- scDeps, cellUuid c == u] of
        c : _ -> pure (Right (Left c))
        [] -> pure (Left "not found (outside this task's scope)")
  Just (THash h)
    | Just c <- lookupByHash h -> pure (Right (Left c))
    | h `elem` resAllowedHashes scResolver ->
        maybe (Left "not found") (Right . Right) <$> getBlob conn h
    | otherwise -> pure (Left "not found (outside this task's scope)")
  where
    lookupByHash h = case [c | c <- scDeps, cellBlob c == Just h] of
      c : _ -> Just c
      [] -> Nothing

blobView :: Bool -> Blob -> Value
blobView withContent b =
  object $
    [ "hash" .= blobHash b
    , "media_type" .= blobMediaType b
    , "size" .= blobSize b
    , "children" .= blobChildren b
    ]
      ++ [ "content" .= TE.decodeUtf8Lenient (blobContent b)
         | withContent
         , "text/" `T.isPrefixOf` blobMediaType b || blobMediaType b `elem` ["application/json", "image/svg+xml"]
         ]

hermeticToolNames :: [Text]
hermeticToolNames = ["get_task", "lookup_cell", "get_cell", "submit"]

hermeticTools :: Conn -> Build -> Text -> [Tool]
hermeticTools conn build token =
  [ Tool
      { toolName = "get_task"
      , toolDescription =
          "Get the cell you have been asked to implement: its name, content type, description and \
          \attributes (with references to other cells shown as blob hashes), its dependencies, and \
          \instructions for how to write the declaration."
      , toolSchema = schemaObject [] []
      , toolRun = \_ -> withScope $ \sc -> taskView conn build sc
      }
  , Tool
      { toolName = "lookup_cell"
      , toolDescription =
          "Look up a cell (or asset blob) by UUID, blob hash, or reference like M_<hash>.x / C_<hash>. \
          \Returns brief metadata. Only cells in your task's dependency scope are visible."
      , toolSchema = schemaObject [("id", pString "UUID, sha256 hash, or M_/C_ reference")] ["id"]
      , toolRun = \args -> withScope $ \sc -> either (pure . Left) (lookupBrief sc) (reqArg "id" args)
      }
  , Tool
      { toolName = "get_cell"
      , toolDescription =
          "Get full metadata about a cell by UUID, blob hash or M_/C_ reference: description, \
          \attributes (references translated to hashes), and the generated source of its blob."
      , toolSchema = schemaObject [("id", pString "UUID, sha256 hash, or M_/C_ reference")] ["id"]
      , toolRun = \args -> withScope $ \sc -> either (pure . Left) (lookupFull sc) (reqArg "id" args)
      }
  , Tool
      { toolName = "submit"
      , toolDescription =
          "Submit the source code of your declaration. It is validated (references must be to \
          \dependencies in scope; the required identifier must be defined) and compiled (Haskell with \
          \ghc, TypeScript with tsc). On error, fix the source \
          \and submit again. The last successful submission is the one used."
      , toolSchema = schemaObject [("source", pString "The declaration's source code")] ["source"]
      , toolRun = \args -> withScope $ \sc -> case reqArg "source" args of
          Left e -> pure (Left e)
          Right src -> case assemble (cellContentType (scTask sc)) (scResolver sc) src of
            Left e -> pure (Left ("rejected: " <> e))
            Right asm ->
              checkCandidate logger conn build (asmMediaType asm) (TE.encodeUtf8 (asmContent asm)) (asmChildren asm) >>= \case
                Left e -> pure (Left ("rejected: does not compile:\n" <> e))
                Right _ -> do
                  submitToSession conn ("hermetic:" <> token) token src
                  pure . Right $
                    object
                      [ "accepted" .= True
                      , "generated_blob_content" .= asmContent asm
                      , "children" .= asmChildren asm
                      , "next" .= ("You are done. Reply with a one-line summary." :: Text)
                      ]
      }
  ]
  where
    withScope k = loadScope conn token >>= either (pure . Left) k

    -- stdout is the MCP channel.
    logger = TIO.hPutStrLn stderr . ("djabba: " <>)

    lookupBrief sc raw =
      lookupInScope conn sc raw >>= \case
        Left e -> pure (Left e)
        Right (Left c) -> pure (Right (briefCell c))
        Right (Right b) -> pure (Right (blobView False b))

    lookupFull sc raw =
      lookupInScope conn sc raw >>= \case
        Left e -> pure (Left e)
        Right (Right b) -> pure (Right (blobView True b))
        Right (Left c) -> do
          src <- maybe (pure Nothing) (getBlob conn) (cellBlob c)
          direct <- cellDirectRefs conn (cellUuid c)
          pure $ do
            meta <- translatedCell (scResolver sc) c
            pure $
              object
                [ "cell" .= meta
                , "depends_on" .= [briefCell d | d <- scDeps sc, cellUuid d `elem` direct]
                , "blob" .= fmap (blobView True) src
                ]

hermeticInstructions :: Text
hermeticInstructions =
  "djabba hermetic MCP. Use get_task to see what to implement, lookup_cell/get_cell to inspect \
  \dependencies, and submit to deliver the declaration."

inferiorSystemPrompt :: Text
inferiorSystemPrompt =
  T.unlines
    [ "You are an inferior code-generation agent run by djabba."
    , "You have no shell, no file system and no web access. Your only tools are djabba's"
    , "hermetic MCP tools: get_task, lookup_cell, get_cell and submit."
    , ""
    , "Your job is to write exactly one declaration: the cell described in your prompt."
    , "1. Read the task. Use get_cell on dependencies (by hash or M_/C_ reference) when you"
    , "   need their exact definitions."
    , "2. Write the declaration following the task's `how_to_write_it` instructions."
    , "   Other cells are referred to by blob hash, e.g. M_<hash>.x or M_<hash>.T."
    , "3. Call submit with the source. It is compiled; if it is rejected, fix it and submit again."
    , "4. Once accepted, reply with a one-line summary and stop."
    , "Do not ask questions; make reasonable choices and note them in a code comment."
    ]

-- | The prompt file given to the inferior agent.
taskPrompt :: Conn -> Build -> Text -> IO (Either Text Text)
taskPrompt conn build token =
  loadScope conn token >>= \case
    Left e -> pure (Left e)
    Right sc ->
      taskView conn build sc >>= \case
        Left e -> pure (Left e)
        Right v ->
          pure . Right $
            T.unlines
              [ "# djabba task"
              , ""
              , "Implement the following cell, then call the `submit` tool with its source."
              , ""
              , "```json"
              , TE.decodeUtf8 (BL.toStrict (AP.encodePretty v))
              , "```"
              ]

-- | Serve the hermetic MCP for one session on stdio.
runHermetic :: Conn -> Build -> Text -> IO ()
runHermetic conn build token = runServer "djabba-hermetic" hermeticInstructions (const (hermeticTools conn build token))
