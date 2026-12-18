-- | The cells of a database as a YAML file, and back.
--
-- The file is a map from cell UUID to the cell's metadata: @name@,
-- @content_type@, @description@ and @attributes@. Neither the generated
-- code nor its hash is in it: outputs belong to the database.
-- Beside the cells, the key @roots@ maps each root's name to the UUIDs
-- of the cells it records (the blobs it holds are not in the file).
-- (Files written before this had a @hash@ field, which is ignored.)
module Djabba.Yaml
  ( exportCells
  , lockPath
  , writeLock
  , importCellsFile
  ) where

import Control.Monad (forM)
import Data.Aeson (FromJSON (..), Value, object, toJSON, withObject, (.!=), (.:), (.:?), (.=))
import Data.Aeson.Types (parseEither)
import Data.UUID (UUID)
import Data.Bifunctor (first)
import Data.ByteString qualified as BS
import Data.List (elemIndex)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Ord (comparing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.UUID qualified as UUID
import Data.Yaml qualified as Y
import Data.Yaml.Pretty qualified as YP
import Djabba.DB
import Djabba.Types
import System.FilePath (dropExtension, (<.>))

newtype Entry = Entry CellInput

instance FromJSON Entry where
  parseJSON = withObject "cell" $ \o ->
    fmap Entry $
      CellInput
        <$> o .: "name"
        <*> o .:? "description" .!= ""
        <*> o .: "content_type"
        <*> o .:? "attributes" .!= Map.empty

-- | Write every cell, and the cells of every root, to a YAML file.
-- Returns how many cells and roots there were.
exportCells :: Conn -> Actor -> FilePath -> IO (Int, Int)
exportCells conn actor path = do
  cells <- listCells conn
  roots <- listRoots conn
  let doc =
        Map.fromList $
          [(rootsKey, toJSON (Map.fromList [(rootName r, map UUID.toText (rootCells r)) | r <- roots])) | not (null roots)] ++
          [ ( UUID.toText (cellUuid c)
            , object
                [ "name" .= cellName c
                , "content_type" .= cellContentType c
                , "description" .= cellDescription c
                , "attributes" .= cellAttributes c
                ]
            )
          | c <- cells
          ]
      -- Roots first, then a cell's own fields in a fixed order; UUIDs, root
      -- names and attribute keys sorted.
      fields = [rootsKey, "name", "content_type", "description", "attributes"]
      rank k = (fromMaybe (length fields) (elemIndex k fields), k)
  BS.writeFile path (YP.encodePretty (YP.setConfCompare (comparing rank) YP.defConfig) (doc :: Map Text Value))
  audit conn actor $
    "export " <> T.pack (show (length cells)) <> " cells and " <> T.pack (show (length roots)) <> " roots to " <> T.pack path
  pure (length cells, length roots)

-- | The one key of the file that is not a cell's UUID.
rootsKey :: Text
rootsKey = "roots"

-- | The lock file that goes with a cells file: @djabba.lock.yaml@ beside
-- @djabba.yaml@.
lockPath :: FilePath -> FilePath
lockPath yaml = dropExtension yaml <.> "lock.yaml"

-- | Write the lock file: a map from the UUID of each realized cell to the
-- hash of its output blob. Unrealized cells are left out. Returns how
-- many cells it lists.
writeLock :: Conn -> FilePath -> IO Int
writeLock conn path = do
  cells <- listCells conn
  let doc = Map.fromList [(UUID.toText (cellUuid c), unHash h) | c <- cells, Just h <- [cellBlob c]]
  BS.writeFile path (Y.encode (doc :: Map Text Text))
  pure (Map.size doc)

-- | Create or update the cells listed in a YAML file ('importCells').
importCellsFile :: Conn -> Actor -> FilePath -> IO (Either Text ImportReport)
importCellsFile conn actor path =
  Y.decodeFileEither path >>= \case
    Left e -> pure (Left (T.pack path <> ": " <> T.pack (Y.prettyPrintParseException e)))
    Right doc -> case parsed doc of
      Left e -> pure (Left (T.pack path <> ": " <> e))
      Right (items, roots) -> do
        r <- importCells conn actor items roots
        either
          (const (pure ()))
          ( \_ ->
              audit conn actor $
                "import " <> T.pack (show (length items)) <> " cells and " <> T.pack (show (length roots)) <> " roots from " <> T.pack path
          )
          r
        pure (first ((T.pack path <> ": ") <>) r)
  where
    parsed :: Map Text Value -> Either Text ([(UUID, CellInput)], [(Text, [UUID])])
    parsed doc = do
      items <- traverse entry (Map.toList (Map.delete rootsKey doc))
      roots <- case Map.lookup rootsKey doc of
        Nothing -> Right []
        Just v -> do
          m <- first (\e -> "roots: " <> T.pack e) (parseEither parseJSON v)
          forM (Map.toList (m :: Map Text [Text])) $ \(name, us) ->
            (name,) <$> traverse (\u -> maybe (Left ("root " <> name <> ": not a UUID: " <> u)) Right (UUID.fromText u)) us
      pure (items, roots)
    entry (k, v) = do
      e <- first (\err -> k <> ": " <> T.pack err) (parseEither parseJSON v)
      entry' (k, e)
    entry' (k, Entry ci) = case UUID.fromText k of
      Nothing -> Left ("not a UUID: " <> k)
      Just u -> Right (u, ci)
