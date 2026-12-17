-- | The cells of a database as a YAML file, and back.
--
-- The file is a map from cell UUID to the cell's metadata: @name@,
-- @content_type@, @description@, @attributes@ and, for a realized cell,
-- the @hash@ of its output blob. Generated code is not in it.
module Djabba.Yaml
  ( exportCells
  , importCellsFile
  ) where

import Data.Aeson (FromJSON (..), Value, object, withObject, (.!=), (.:), (.:?), (.=))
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

data Entry = Entry CellInput (Maybe Hash)

instance FromJSON Entry where
  parseJSON = withObject "cell" $ \o -> do
    ci <-
      CellInput
        <$> o .: "name"
        <*> o .:? "description" .!= ""
        <*> o .: "content_type"
        <*> o .:? "attributes" .!= Map.empty
    h <- o .:? "hash"
    hash <- traverse (either (fail . T.unpack) pure . parseHash) (h :: Maybe Text)
    pure (Entry ci hash)

-- | Write every cell to a YAML file. Returns how many there were.
exportCells :: Conn -> Actor -> FilePath -> IO Int
exportCells conn actor path = do
  cells <- listCells conn
  let doc =
        Map.fromList
          [ ( UUID.toText (cellUuid c)
            , object $
                [ "name" .= cellName c
                , "content_type" .= cellContentType c
                , "description" .= cellDescription c
                , "attributes" .= cellAttributes c
                ]
                  ++ ["hash" .= h | Just h <- [cellBlob c]]
            )
          | c <- cells
          ]
      -- A cell's own fields in a fixed order; UUIDs and attribute keys sorted.
      fields = ["name", "content_type", "description", "attributes", "hash"] :: [Text]
      rank k = (fromMaybe (length fields) (elemIndex k fields), k)
  BS.writeFile path (YP.encodePretty (YP.setConfCompare (comparing rank) YP.defConfig) (doc :: Map Text Value))
  audit conn actor ("export " <> T.pack (show (length cells)) <> " cells to " <> T.pack path)
  pure (length cells)

-- | Create or update the cells listed in a YAML file ('importCells').
importCellsFile :: Conn -> Actor -> FilePath -> IO (Either Text ImportReport)
importCellsFile conn actor path =
  Y.decodeFileEither path >>= \case
    Left e -> pure (Left (T.pack path <> ": " <> T.pack (Y.prettyPrintParseException e)))
    Right doc -> case traverse entry (Map.toList (doc :: Map Text Entry)) of
      Left e -> pure (Left (T.pack path <> ": " <> e))
      Right items -> do
        r <- importCells conn actor items
        either (const (pure ())) (\_ -> audit conn actor ("import " <> T.pack (show (length items)) <> " cells from " <> T.pack path)) r
        pure (first ((T.pack path <> ": ") <>) r)
  where
    entry (k, Entry ci h) = case UUID.fromText k of
      Nothing -> Left ("not a UUID: " <> k)
      Just u -> Right (u, ci, h)
