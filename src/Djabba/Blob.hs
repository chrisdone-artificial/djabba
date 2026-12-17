-- | Content addressing.
--
-- A blob's hash is the plain sha256 of its bytes. Blobs form a Merkle
-- forest because a blob's children are named /inside/ its content: generated
-- code mentions @M_<hash>@ for each dependency, so the parent's hash covers
-- the children's hashes. Opaque blobs that declare children must likewise
-- mention each child's hash in their content (e.g. a manifest).
module Djabba.Blob
  ( sha256Hex
  , hashBytes
  , missingChildren
  ) where

import Crypto.Hash.SHA256 qualified as SHA256
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as B16
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import Djabba.Types

sha256Hex :: ByteString -> Text
sha256Hex = TE.decodeUtf8 . B16.encode . SHA256.hash

hashBytes :: ByteString -> Hash
hashBytes = Hash . sha256Hex

-- | Which of the given hashes do not appear in the content? Used to keep
-- the Merkle property for blobs with explicit children.
missingChildren :: ByteString -> [Hash] -> [Hash]
missingChildren content =
  filter (\(Hash h) -> not (TE.encodeUtf8 h `BS.isInfixOf` content))
