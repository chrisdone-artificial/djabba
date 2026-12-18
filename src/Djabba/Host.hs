-- | The host MCP: how humans (or their own Claude sessions) direct djabba.
module Djabba.Host
  ( hostTools
  , hostInstructions
  , runHost
  ) where

import Data.Aeson (Value, object, toJSON, (.=))
import Data.ByteString.Base64 qualified as B64
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Control.Monad (forM)
import Data.Maybe (catMaybes, fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.UUID (UUID)
import Data.UUID qualified as UUID
import Djabba.Compile
import Djabba.DB
import Djabba.Export
import Djabba.Graph
import Djabba.MCP
import Djabba.Realize
import Djabba.Types
import Djabba.Yaml

hostInstructions :: Text
hostInstructions =
  T.unlines
    [ "djabba host MCP. djabba stores cells (one declaration each: haskell-value, haskell-type,"
    , "typescript-value, typescript-type, css-decl) and content-addressed blobs. A cell refers to"
    , "other cells by UUID: bare UUIDs in descriptions, M_<uuid_with_underscores>.x / .T in"
    , "Haskell/TypeScript attributes, C_<uuid_with_underscores> in CSS. realize_cell runs hermetic"
    , "inferior agents to generate code; the output blob refers to dependencies by blob hash."
    , "Roots name sets of blobs to keep (gc deletes the rest) and export."
    ]

-- | Why a root no longer matches the cells it records: one line for each
-- cell that is gone, unrealized, or whose output is not among the root's
-- blobs. Empty if the root is up to date.
rootStale :: Conn -> Root -> IO [Text]
rootStale conn r = fmap catMaybes . forM (rootCells r) $ \u ->
  let cell c = "cell " <> UUID.toText u <> maybe "" (\x -> " (" <> cellName x <> ")") c
   in getCell conn u >>= \mc -> pure $ case (mc, mc >>= cellBlob) of
        (Nothing, _) -> Just (cell mc <> " no longer exists")
        (_, Nothing) -> Just (cell mc <> " is not realized")
        (_, Just h)
          | h `elem` rootBlobs r -> Nothing
          | otherwise -> Just (cell mc <> " now has output " <> unHash h <> ", which the root does not hold")

parseUuid :: Text -> Either Text UUID
parseUuid t = maybe (Left ("not a UUID: " <> t)) Right (UUID.fromText (T.strip t))

uuidArg :: Text -> Args -> Either Text UUID
uuidArg k a = reqArg k a >>= parseUuid

hashArg :: Text -> Args -> Either Text Hash
hashArg k a = reqArg k a >>= parseHash

cellView :: Conn -> Cell -> IO Value
cellView conn c = do
  deps <- cellDirectRefs conn (cellUuid c)
  dependents <- filter (/= cellUuid c) <$> dependentClosure conn (cellUuid c)
  assets <- cellAssets conn (cellUuid c)
  out <- maybe (pure Nothing) (getBlob conn) (cellBlob c)
  pure $
    object
      [ "cell" .= c
      , "depends_on" .= deps
      , "transitive_dependents" .= dependents
      , "assets" .= assets
      , "output" .= fmap (\b -> TE.decodeUtf8Lenient (blobContent b)) out
      ]

hostTools :: Env -> [Tool]
hostTools env@Env {envConn = conn, envActor = actor, envBuild = build, envYaml = yaml} =
  [ Tool
      { toolName = "define_cell"
      , toolDescription =
          "Define a new cell. Returns its UUID. References to other cells in the description/attributes \
          \must exist; they become dependency edges."
      , toolSchema =
          schemaObject
            [ ("name", pString "Human-readable name")
            , ("description", pString "What the declaration should be/do. May mention other cells by UUID.")
            , ("content_type", pStringEnum (map contentTypeText allContentTypes) "Content type")
            , ( "attributes"
              , pStringMap
                  "Content-type specific attributes, e.g. type-signature, property-tests, examples. \
                  \Refer to other cells as M_<uuid_underscored>.x/.T (Haskell/TS) or C_<uuid_underscored> (CSS)."
              )
            ]
            ["name", "description", "content_type"]
      , toolRun = \a -> either (pure . Left) id $ do
          ci <-
            CellInput
              <$> reqArg "name" a
              <*> reqArg "description" a
              <*> reqArg "content_type" a
              <*> (fromMaybe Map.empty <$> optArg "attributes" a)
          pure $ fmap (\u -> object ["uuid" .= u]) <$> insertCell conn actor ci
      }
  , Tool
      { toolName = "update_cell"
      , toolDescription =
          "Modify an existing cell. Omitted fields are unchanged; `attributes` replaces the whole map \
          \(use `set_attributes`/`remove_attributes` to edit individual keys). Unlinks the cell's \
          \output blob and those of all its transitive dependents."
      , toolSchema =
          schemaObject
            [ ("uuid", pString "Cell UUID")
            , ("name", pString "New name")
            , ("description", pString "New description")
            , ("content_type", pStringEnum (map contentTypeText allContentTypes) "New content type")
            , ("attributes", pStringMap "Replace all attributes")
            , ("set_attributes", pStringMap "Set these attribute keys")
            , ("remove_attributes", pStringArray "Remove these attribute keys")
            ]
            ["uuid"]
      , toolRun = \a -> either (pure . Left) id $ do
          u <- uuidArg "uuid" a
          name <- optArg "name" a
          desc <- optArg "description" a
          ct <- optArg "content_type" a
          attrs <- optArg "attributes" a
          setA <- fromMaybe Map.empty <$> optArg "set_attributes" a
          rmA <- fromMaybe [] <$> optArg "remove_attributes" a
          pure $
            getCell conn u >>= \case
              Nothing -> pure (Left ("no such cell: " <> UUID.toText u))
              Just c -> do
                let attrs' :: Map Text Text
                    attrs' =
                      foldr Map.delete (Map.union setA (fromMaybe (cellAttributes c) attrs)) rmA
                    ci =
                      CellInput
                        (fromMaybe (cellName c) name)
                        (fromMaybe (cellDescription c) desc)
                        (fromMaybe (cellContentType c) ct)
                        attrs'
                fmap (\inv -> object ["uuid" .= u, "invalidated" .= inv]) <$> updateCell conn actor u ci
      }
  , Tool
      { toolName = "get_cell"
      , toolDescription = "Get a cell's metadata, dependencies, dependents, and current output source."
      , toolSchema = schemaObject [("uuid", pString "Cell UUID")] ["uuid"]
      , toolRun = \a -> either (pure . Left) id $ do
          u <- uuidArg "uuid" a
          pure $ getCell conn u >>= maybe (pure (Left "no such cell")) (fmap Right . cellView conn)
      }
  , Tool
      { toolName = "list_cells"
      , toolDescription = "List all cells (uuid, name, content type, output hash)."
      , toolSchema =
          schemaObject
            [("content_type", pStringEnum (map contentTypeText allContentTypes) "Only this content type")]
            []
      , toolRun = \a -> either (pure . Left) id $ do
          ct <- optArg "content_type" a
          pure $ do
            cs <- listCells conn
            pure . Right . toJSON $
              [ object
                  [ "uuid" .= cellUuid c
                  , "name" .= cellName c
                  , "content_type" .= cellContentType c
                  , "blob" .= cellBlob c
                  ]
              | c <- cs
              , maybe True (== cellContentType c) ct
              ]
      }
  , Tool
      { toolName = "delete_cell"
      , toolDescription = "Delete a cell. Refused if other cells reference it or a root holds it."
      , toolSchema = schemaObject [("uuid", pString "Cell UUID")] ["uuid"]
      , toolRun = \a -> either (pure . Left) id $ do
          u <- uuidArg "uuid" a
          pure $ fmap (const (object ["deleted" .= u])) <$> deleteCell conn actor u
      }
  , Tool
      { toolName = "cell_graph"
      , toolDescription =
          "The topological graph of a cell: its transitive dependencies (default) or dependents, \
          \ordered dependencies-first, with edges, realization status and any cycles."
      , toolSchema =
          schemaObject
            [ ("uuid", pString "Cell UUID")
            , ("direction", pStringEnum ["dependencies", "dependents"] "Which way to walk (default dependencies)")
            ]
            ["uuid"]
      , toolRun = \a -> either (pure . Left) id $ do
          u <- uuidArg "uuid" a
          d <- optArg "direction" a
          dir <- case d :: Maybe Text of
            Nothing -> Right Dependencies
            Just "dependencies" -> Right Dependencies
            Just "dependents" -> Right Dependents
            Just x -> Left ("bad direction: " <> x)
          pure $ Right . toJSON <$> cellGraph conn dir u
      }
  , Tool
      { toolName = "realize_cell"
      , toolDescription =
          "Realize a cell into a blob: runs a hermetic inferior agent for each unrealized cell in its \
          \dependency closure, in topological order. Afterwards djabba.lock.yaml, beside djabba.yaml, is rewritten: a map from the UUID of \
          \each realized cell to the hash of its output blob. Haskell is compiled with ghc (TypeScript with tsc, \
          \if installed) under the dist directory, and code that does not compile is not stored. \
          \Blocks until done."
      , toolSchema =
          schemaObject
            [ ("uuid", pString "Cell UUID")
            , ("force", pBool "Re-realize the cell even if it already has an output")
            ]
            ["uuid"]
      , toolRun = \a -> either (pure . Left) id $ do
          u <- uuidArg "uuid" a
          force <- fromMaybe False <$> optArg "force" a
          pure $ fmap (\rs -> object ["realized" .= rs]) <$> realize env force u
      }
  , Tool
      { toolName = "adopt_cell"
      , toolDescription =
          "Give a cell its output from source you already have, instead of having an agent write it \
          \(e.g. when porting existing code). Write the source as an agent would: one declaration \
          \named x or T (CSS: classes prefixed C_SELF), no module header, no imports of other cells. \
          \Refer to other cells as M_<uuid_underscored>.x/.T or C_<uuid_underscored>; they must be \
          \dependencies of the cell (named in its description or attributes) and already have \
          \outputs. The source must compile. Replacing a different output unlinks the outputs of \
          \the cell's dependents (`invalidated`). The lock file is rewritten."
      , toolSchema =
          schemaObject
            [ ("uuid", pString "Cell UUID")
            , ("source", pString "The declaration's source")
            ]
            ["uuid", "source"]
      , toolRun = \a -> either (pure . Left) id $ do
          u <- uuidArg "uuid" a
          src <- reqArg "source" a
          pure $ fmap (\(h, lost) -> object ["uuid" .= u, "hash" .= h, "invalidated" .= lost]) <$> adopt env u src
      }
  , Tool
      { toolName = "put_blob"
      , toolDescription =
          "Store an opaque blob (e.g. a PNG). Give `text` or `base64`. Children (Merkle edges) must \
          \already exist and their hashes must appear in the content."
      , toolSchema =
          schemaObject
            [ ("media_type", pString "e.g. image/png, text/plain")
            , ("text", pString "UTF-8 content")
            , ("base64", pString "Base64 content")
            , ("children", pStringArray "Hashes of child blobs")
            ]
            ["media_type"]
      , toolRun = \a -> either (pure . Left) id $ do
          mt <- reqArg "media_type" a
          txt <- optArg "text" a
          b64 <- optArg "base64" a
          kids <- fromMaybe [] <$> optArg "children" a
          bytes <- case (txt, b64) of
            (Just t, Nothing) -> Right (TE.encodeUtf8 t)
            (Nothing, Just b) -> either (Left . T.pack) Right (B64.decode (TE.encodeUtf8 b))
            _ -> Left "give exactly one of text or base64"
          pure $ fmap (\h -> object ["hash" .= h]) <$> withTxE conn (putBlob conn actor mt bytes kids)
      }
  , Tool
      { toolName = "get_blob"
      , toolDescription = "Get a blob's metadata, children, and content (text, or base64 for binary)."
      , toolSchema = schemaObject [("hash", pString "sha256")] ["hash"]
      , toolRun = \a -> either (pure . Left) id $ do
          h <- hashArg "hash" a
          pure $
            getBlob conn h >>= \case
              Nothing -> pure (Left "no such blob")
              Just b -> do
                cells <- cellsByOutput conn h
                let isText = "text/" `T.isPrefixOf` blobMediaType b
                pure . Right $
                  object
                    [ "hash" .= blobHash b
                    , "media_type" .= blobMediaType b
                    , "size" .= blobSize b
                    , "children" .= blobChildren b
                    , "output_of_cells" .= cells
                    , if isText
                        then "text" .= TE.decodeUtf8Lenient (blobContent b)
                        else "base64" .= TE.decodeUtf8 (B64.encode (blobContent b))
                    ]
      }
  , Tool
      { toolName = "set_root"
      , toolDescription =
          "Create or replace a named root (e.g. hs-main, ts-main): a set of blob hashes to keep and \
          \export. Cells given are recorded and their current outputs added (they must be realized)."
      , toolSchema =
          schemaObject
            [ ("name", pString "Root name")
            , ("cells", pStringArray "Cell UUIDs whose outputs to include")
            , ("blobs", pStringArray "Blob hashes to include")
            ]
            ["name"]
      , toolRun = \a -> either (pure . Left) id $ do
          name <- reqArg "name" a
          cells <- traverse parseUuid . fromMaybe [] =<< optArg "cells" a
          blobs <- traverse parseHash . fromMaybe [] =<< optArg "blobs" a
          pure $ fmap toJSON <$> setRoot conn actor name cells blobs
      }
  , Tool
      { toolName = "realize_root"
      , toolDescription =
          "Realize every cell a root records, and all they depend on, one cell at a time (as \
          \realize_cell does), then point the root at those cells' current outputs. If a cell \
          \fails, the root is left as it was. Refused for a root that holds blobs besides its \
          \cells' outputs. Blocks until done."
      , toolSchema = schemaObject [("name", pString "Root name")] ["name"]
      , toolRun = \a -> either (pure . Left) id $ do
          name <- reqArg "name" a
          pure $ fmap (\(root, rs) -> object ["root" .= root, "realized" .= rs]) <$> realizeRoot env name
      }
  , Tool
      { toolName = "delete_root"
      , toolDescription = "Delete a named root. Its blobs become garbage unless otherwise reachable."
      , toolSchema = schemaObject [("name", pString "Root name")] ["name"]
      , toolRun = \a -> either (pure . Left) id $ do
          name <- reqArg "name" a
          pure $ fmap (const (object ["deleted" .= (name :: Text)])) <$> deleteRoot conn actor name
      }
  , Tool
      { toolName = "list_roots"
      , toolDescription = "List all roots."
      , toolSchema = schemaObject [] []
      , toolRun = \_ -> Right . toJSON <$> listRoots conn
      }
  , Tool
      { toolName = "export_root"
      , toolDescription =
          "Write a root's blobs and all their descendants as source files (M_<hash>.hs/.ts, \
          \C_<hash>.css, ...) into a directory, with a manifest."
      , toolSchema =
          schemaObject [("name", pString "Root name"), ("dir", pString "Output directory")] ["name", "dir"]
      , toolRun = \a -> either (pure . Left) id $ do
          name <- reqArg "name" a
          dir <- reqArg "dir" a
          pure $
            getRoot conn name >>= \case
              Nothing -> pure (Left ("no such root: " <> name))
              Just r -> do
                files <- exportBlobs conn (rootBlobs r) (T.unpack dir)
                audit conn actor ("export root " <> name <> " to " <> dir)
                pure (Right (object ["files" .= files]))
      }
  , Tool
      { toolName = "export"
      , toolDescription =
          "Write every cell to a YAML file: a map from cell UUID to its name, content_type, \
          \description and attributes, plus `roots`, a map from each root's name to the UUIDs of \
          \the cells it records. Generated code and hashes are not included."
      , toolSchema = schemaObject [("path", pString "The file to write (default: djabba.yaml next to the database)")] []
      , toolRun = \a -> either (pure . Left) id $ do
          path <- maybe yaml T.unpack <$> optArg "path" a
          pure $ do
            (n, r) <- exportCells conn actor path
            pure (Right (object ["path" .= path, "cells" .= n, "roots" .= r]))
      }
  , Tool
      { toolName = "lock"
      , toolDescription =
          "Rewrite the lock file: a map from the UUID of each realized cell to the hash of its \
          \output blob, as the database has them now. realize_cell does this itself; use this \
          \after update_cell, import or delete_cell, which unlink outputs without rewriting it."
      , toolSchema = schemaObject [("path", pString "The file to write (default: djabba.lock.yaml next to the database)")] []
      , toolRun = \a -> either (pure . Left) id $ do
          path <- maybe (lockPath yaml) T.unpack <$> optArg "path" a
          pure $ do
            n <- writeLock conn path
            pure (Right (object ["path" .= path, "cells" .= n]))
      }
  , Tool
      { toolName = "import"
      , toolDescription =
          "Read a YAML file written by `export` and create or update the cells in it, keeping \
          \their UUIDs, all or nothing. Cells not in the file are left alone. A cell that changes \
          \loses its output, as do its dependents, as with update_cell (`invalidated`). Each root \
          \in the file is made to record the cells listed for it, keeping the blobs it holds; \
          \roots not in the file are left alone. The file carries no outputs: run realize_root \
          \after importing, which realizes the cells and points the root at their outputs."
      , toolSchema = schemaObject [("path", pString "The file to read (default: djabba.yaml next to the database)")] []
      , toolRun = \a -> either (pure . Left) id $ do
          path <- maybe yaml T.unpack <$> optArg "path" a
          pure $
            fmap
              ( \ImportReport {..} ->
                  object
                    [ "path" .= path
                    , "created" .= importCreated
                    , "updated" .= importUpdated
                    , "unchanged" .= length importUnchanged
                    , "invalidated" .= importInvalidated
                    , "roots" .= importRoots
                    ]
              )
              <$> importCellsFile conn actor path
      }
  , Tool
      { toolName = "compile_root"
      , toolDescription =
          "Compile a root: write its blobs and all their descendants into <dist>/<root name>/ and \
          \compile them there. Haskell: generates a Main.hs whose main is the `x` of the root's \
          \Haskell blob (exactly one, an IO action) and builds an executable named after the root \
          \with `ghc --make -j`. TypeScript: generates a main.ts that calls the `x` of the root's \
          \TypeScript blob (exactly one, a function of no arguments), compiles to .js with `tsc`, \
          \bundles it into bundle.js if `esbuild` is installed, and writes an index.html that \
          \loads the script. Refused if a cell the root records is unrealized, deleted, or has an \
          \output that is not one of the root's blobs: realize_root brings the root up to date."
      , toolSchema = schemaObject [("name", pString "Root name")] ["name"]
      , toolRun = \a -> either (pure . Left) id $ do
          name <- reqArg "name" a
          pure $
            getRoot conn name >>= \case
              Nothing -> pure (Left ("no such root: " <> name))
              Just r ->
                rootStale conn r >>= \case
                  [] -> compileRoot (envProgress env) conn actor build r
                  stale ->
                    pure . Left $
                      "root "
                        <> name
                        <> " is out of date; run realize_root (or set_root) first:\n"
                        <> T.intercalate "\n" (map ("  " <>) stale)
      }
  , Tool
      { toolName = "gc"
      , toolDescription =
          "Delete blobs not reachable from any root or any cell's current output/asset links, and \
          \their directories under the dist directory."
      , toolSchema = schemaObject [] []
      , toolRun = \_ -> do
          dead <- gc conn actor
          mapM_ (removeBlobDist (buildDist build)) dead
          pure (Right (object ["deleted" .= dead]))
      }
  , Tool
      { toolName = "audit_log"
      , toolDescription = "The plain-text audit log of every change (most recent last)."
      , toolSchema = schemaObject [("limit", pInt "Only the last N entries")] []
      , toolRun = \a -> either (pure . Left) id $ do
          lim <- optArg "limit" a
          pure $ Right . toJSON . renderAudit <$> listAudit conn lim
      }
  ]

renderAudit :: [AuditEntry] -> Text
renderAudit es =
  T.unlines
    [ "#" <> T.pack (show auditId) <> " " <> T.pack (show auditAt) <> " [" <> auditActor <> "] " <> auditText
    | AuditEntry {..} <- es
    ]

runHost :: Env -> IO ()
runHost env = runServer "djabba" hostInstructions (\progress -> hostTools env {envProgress = progress})
