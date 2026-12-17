-- | Core domain types for djabba.
module Djabba.Types
  ( ContentType (..)
  , allContentTypes
  , contentTypeText
  , parseContentType
  , Kind (..)
  , contentTypeKind
  , Lang (..)
  , contentTypeLang
  , langPrefix
  , langMediaType
  , contentTypeIdentifier
  , Hash (..)
  , parseHash
  , isHashText
  , Cell (..)
  , CellInput (..)
  , Blob (..)
  , Root (..)
  , AuditEntry (..)
  , uuidUnderscored
  , isHexChar
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), object, withText, (.=))
import Data.ByteString (ByteString)
import Data.Char (isDigit)
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import Data.UUID (UUID)
import Data.UUID qualified as UUID

-- | The content type of a cell. Each cell holds exactly one declaration.
data ContentType
  = HaskellValue
  | HaskellType
  | TypeScriptValue
  | TypeScriptType
  | CssDecl
  deriving stock (Eq, Ord, Show, Enum, Bounded)

allContentTypes :: [ContentType]
allContentTypes = [minBound .. maxBound]

contentTypeText :: ContentType -> Text
contentTypeText = \case
  HaskellValue -> "haskell-value"
  HaskellType -> "haskell-type"
  TypeScriptValue -> "typescript-value"
  TypeScriptType -> "typescript-type"
  CssDecl -> "css-decl"

parseContentType :: Text -> Either Text ContentType
parseContentType t =
  case [ct | ct <- allContentTypes, contentTypeText ct == t] of
    (ct : _) -> Right ct
    [] ->
      Left
        ( "unknown content type "
            <> T.pack (show t)
            <> "; expected one of: "
            <> T.intercalate ", " (map contentTypeText allContentTypes)
        )

instance ToJSON ContentType where
  toJSON = toJSON . contentTypeText

instance FromJSON ContentType where
  parseJSON = withText "ContentType" (either (fail . T.unpack) pure . parseContentType)

data Kind = KindValue | KindType | KindDecl
  deriving stock (Eq, Show)

contentTypeKind :: ContentType -> Kind
contentTypeKind = \case
  HaskellValue -> KindValue
  HaskellType -> KindType
  TypeScriptValue -> KindValue
  TypeScriptType -> KindType
  CssDecl -> KindDecl

instance ToJSON Kind where
  toJSON = \case
    KindValue -> "value"
    KindType -> "type"
    KindDecl -> "decl"

data Lang = Haskell | TypeScript | Css
  deriving stock (Eq, Show)

contentTypeLang :: ContentType -> Lang
contentTypeLang = \case
  HaskellValue -> Haskell
  HaskellType -> Haskell
  TypeScriptValue -> TypeScript
  TypeScriptType -> TypeScript
  CssDecl -> Css

-- | The prefix used to refer to another cell from code in this language.
-- Haskell and TypeScript use module names (@M_<id>.x@ / @M_<id>.T@);
-- CSS uses a class-name prefix (@C_<id>@).
langPrefix :: Lang -> Text
langPrefix = \case
  Haskell -> "M_"
  TypeScript -> "M_"
  Css -> "C_"

langMediaType :: Lang -> Text
langMediaType = \case
  Haskell -> "text/x-haskell"
  TypeScript -> "text/typescript"
  Css -> "text/css"

-- | The identifier a cell of this content type must define.
contentTypeIdentifier :: ContentType -> Text
contentTypeIdentifier ct = case contentTypeKind ct of
  KindValue -> "x"
  KindType -> "T"
  KindDecl -> "C_SELF"

-- | A lowercase hex SHA-256 digest.
newtype Hash = Hash {unHash :: Text}
  deriving stock (Eq, Ord, Show)

instance ToJSON Hash where
  toJSON = toJSON . unHash

instance FromJSON Hash where
  parseJSON = withText "Hash" (either (fail . T.unpack) pure . parseHash)

isHexChar :: Char -> Bool
isHexChar c = isDigit c || (c >= 'a' && c <= 'f')

isHashText :: Text -> Bool
isHashText t = T.length t == 64 && T.all isHexChar t

parseHash :: Text -> Either Text Hash
parseHash t
  | isHashText t' = Right (Hash t')
  | otherwise = Left ("not a sha256 hash (64 lowercase hex chars): " <> t)
  where
    t' = T.toLower (T.strip t)

-- | @564c2ddc-24a7-...@ becomes @564c2ddc_24a7_...@.
uuidUnderscored :: UUID -> Text
uuidUnderscored = T.replace "-" "_" . UUID.toText

data Cell = Cell
  { cellUuid :: UUID
  , cellName :: Text
  , cellDescription :: Text
  , cellContentType :: ContentType
  , cellAttributes :: Map Text Text
  , cellBlob :: Maybe Hash
  -- ^ The current realization, if any. Cleared when the cell (or anything it
  -- depends on) changes.
  , cellCreatedAt :: UTCTime
  , cellUpdatedAt :: UTCTime
  }
  deriving stock (Eq, Show)

instance ToJSON Cell where
  toJSON Cell {..} =
    object
      [ "uuid" .= cellUuid
      , "name" .= cellName
      , "description" .= cellDescription
      , "content_type" .= cellContentType
      , "kind" .= contentTypeKind cellContentType
      , "identifier" .= contentTypeIdentifier cellContentType
      , "attributes" .= cellAttributes
      , "blob" .= cellBlob
      , "created_at" .= cellCreatedAt
      , "updated_at" .= cellUpdatedAt
      ]

-- | What a human supplies to define a cell.
data CellInput = CellInput
  { ciName :: Text
  , ciDescription :: Text
  , ciContentType :: ContentType
  , ciAttributes :: Map Text Text
  }
  deriving stock (Eq, Show)

data Blob = Blob
  { blobHash :: Hash
  , blobMediaType :: Text
  , blobContent :: ByteString
  , blobSize :: Int
  , blobChildren :: [Hash]
  , blobCreatedAt :: UTCTime
  }
  deriving stock (Eq, Show)

data Root = Root
  { rootName :: Text
  , rootBlobs :: [Hash]
  , rootCells :: [UUID]
  , rootUpdatedAt :: UTCTime
  }
  deriving stock (Eq, Show)

instance ToJSON Root where
  toJSON Root {..} =
    object
      [ "name" .= rootName
      , "blobs" .= rootBlobs
      , "cells" .= rootCells
      , "updated_at" .= rootUpdatedAt
      ]

data AuditEntry = AuditEntry
  { auditId :: Int
  , auditAt :: UTCTime
  , auditActor :: Text
  , auditText :: Text
  }
  deriving stock (Eq, Show)

instance ToJSON AuditEntry where
  toJSON AuditEntry {..} =
    object ["id" .= auditId, "at" .= auditAt, "actor" .= auditActor, "text" .= auditText]
