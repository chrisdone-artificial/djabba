-- | Materialising blobs (e.g. a root) as files on disk.
module Djabba.Export
  ( exportBlobs
  ) where

import Control.Monad (forM)
import Data.Aeson (object, (.=))
import Data.Aeson.Encode.Pretty qualified as AP
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Maybe (catMaybes)
import Data.Text.IO qualified as TIO
import Djabba.Codegen
import Djabba.DB
import Djabba.Types
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))

-- | Write the given blobs and all their Merkle descendants into a
-- directory, plus a @djabba-manifest.json@. Returns the files written.
exportBlobs :: Conn -> [Hash] -> FilePath -> IO [FilePath]
exportBlobs conn roots dir = do
  createDirectoryIfMissing True dir
  hashes <- blobClosure conn roots
  blobs <- catMaybes <$> mapM (getBlob conn) hashes
  entries <- forM blobs $ \b -> do
    let (name, text, binary) = exportFile b
        path = dir </> name
    case binary of
      Nothing -> TIO.writeFile path text
      Just _ -> BS.writeFile path (blobContent b)
    cells <- cellsByOutput conn (blobHash b)
    cellInfo <- forM cells $ \u -> fmap (\c -> object ["uuid" .= u, "name" .= cellName c]) <$> getCell conn u
    pure
      ( path
      , object
          [ "file" .= name
          , "hash" .= blobHash b
          , "media_type" .= blobMediaType b
          , "children" .= blobChildren b
          , "root" .= (blobHash b `elem` roots)
          , "cells" .= catMaybes cellInfo
          ]
      )
  let manifest = dir </> "djabba-manifest.json"
  BL.writeFile manifest (AP.encodePretty (object ["blobs" .= map snd entries, "roots" .= roots]))
  pure (map fst entries ++ [manifest])
