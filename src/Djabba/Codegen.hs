-- | Translating cell metadata for the inferior agent, turning its
-- submissions into blob content, and rendering blobs as source files.
module Djabba.Codegen
  ( Resolver (..)
  , translateText
  , translateAttrs
  , Assembled (..)
  , assemble
  , exportFile
  , sourceFile
  , languageGuide
  ) where

import Data.ByteString (ByteString)
import Data.Char (isAlphaNum, isSpace)
import Data.List (nub, sort)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.UUID (UUID)
import Data.UUID qualified as UUID
import Djabba.Refs
import Djabba.Types

-- | What the inferior agent may refer to: the realized outputs of the cells
-- in the task's dependency closure, and the asset blobs those cells name.
data Resolver = Resolver
  { resUuidToHash :: Map UUID Hash
  , resAllowedHashes :: [Hash]
  }

-- | Rewrite UUID references to the hashes of their realized blobs.
translateText :: Lang -> Resolver -> Text -> Either Text Text
translateText lang Resolver {..} txt =
  case rewriteRefs f (scanRefs [langPrefix lang] txt) of
    Left t -> Left ("cannot translate reference " <> showTarget t <> " (not realized or not a dependency)")
    Right segs -> Right (renderSegs segs)
  where
    f = \case
      TUuid u -> THash <$> Map.lookup u resUuidToHash
      THash h -> if h `elem` resAllowedHashes then Just (THash h) else Nothing

translateAttrs :: Lang -> Resolver -> Map Text Text -> Either Text (Map Text Text)
translateAttrs lang r = traverse (translateText lang r)

showTarget :: Target -> Text
showTarget = \case
  TUuid u -> UUID.toText u
  THash h -> unHash h

data Assembled = Assembled
  { asmContent :: Text
  , asmChildren :: [Hash]
  , asmMediaType :: Text
  }
  deriving stock (Show)

-- | Turn the inferior agent's submitted declaration into blob content.
--
-- * UUID references are translated to hash references; every hash referred
--   to must be in the resolver's allowed set.
-- * @module@ headers and imports of @M_@ modules written by the agent are
--   dropped and regenerated, so the blob's imports are exactly its children.
-- * The declaration must define the identifier for its kind (@x@ or @T@).
assemble :: ContentType -> Resolver -> Text -> Either Text Assembled
assemble ct res source = do
  translated <- translateText lang res source
  let lns = filter (not . generatedLine) (T.lines translated)
      (pragmas, body) = splitPragmas lns
      bodyText = T.unlines (dropWhileEnd' isBlank (dropWhile isBlank body))
  checkDefines ct bodyText
  let segs = scanRefs [langPrefix lang] bodyText
      hashes = sort (refHashes segs)
      moduleRefs = sort (nub [h | Ref (Prefixed "M_") (THash h) <- segs])
      imports = case lang of
        Haskell -> ["import qualified M_" <> unHash h | h <- moduleRefs]
        TypeScript -> ["import * as M_" <> unHash h <> " from \"./M_" <> unHash h <> "\";" | h <- moduleRefs]
        Css -> []
      content =
        T.unlines (pragmas ++ imports ++ (if null (pragmas ++ imports) then [] else [""]))
          <> bodyText
  if T.null (T.strip bodyText)
    then Left "empty submission"
    else Right (Assembled content hashes (langMediaType lang))
  where
    lang = contentTypeLang ct
    isBlank = T.all isSpace
    dropWhileEnd' p = reverse . dropWhile p . reverse
    generatedLine l =
      let s = T.stripStart l
       in case lang of
            Haskell ->
              "module " `T.isPrefixOf` s
                || any (`T.isPrefixOf` s) ["import qualified M_", "import M_"]
            TypeScript -> "import" `T.isPrefixOf` s && "M_" `T.isInfixOf` s && "from" `T.isInfixOf` s
            Css -> False
    splitPragmas ls = case lang of
      Haskell ->
        let (ps, rest) = span (\l -> "{-#" `T.isPrefixOf` T.stripStart l || isBlank l) ls
         in (filter (not . isBlank) ps, rest)
      _ -> ([], ls)

checkDefines :: ContentType -> Text -> Either Text ()
checkDefines ct body
  | any defines (T.lines body) = Right ()
  | otherwise = Left ("the declaration must define " <> expected)
  where
    ident = contentTypeIdentifier ct
    startsWithWord w l = case T.stripPrefix w l of
      Just rest -> maybe True (not . identChar . fst) (T.uncons rest)
      Nothing -> False
    identChar c = isAlphaNum c || c == '_' || c == '\''
    (defines, expected) = case ct of
      HaskellValue -> (startsWithWord ident, "a top-level value named x (e.g. `x :: Int` / `x = 1`)")
      HaskellType ->
        ( \l -> any (\kw -> startsWithWord (kw <> " " <> ident) l) ["data", "newtype", "type", "type family", "data family", "class"]
        , "a top-level type named T (data/newtype/type/class T)"
        )
      TypeScriptValue ->
        ( \l -> any (\kw -> startsWithWord (kw <> " " <> ident) l) ["export const", "export function", "export let", "export async function", "export class"]
        , "an exported value named x (export const x = ... / export function x(...))"
        )
      TypeScriptType ->
        ( \l -> any (\kw -> startsWithWord (kw <> " " <> ident) l) ["export type", "export interface", "export enum", "export class"]
        , "an exported type named T (export type T = ... / export interface T)"
        )
      CssDecl -> (const True, "")

-- | The file name and contents to write when materialising a blob.
-- Haskell gets its @module M_<hash> where@ header here (it cannot be part
-- of the blob, which would then have to contain its own hash); CSS gets
-- @C_SELF@ replaced by @C_<hash>@.
exportFile :: Blob -> (FilePath, Text, Maybe Text)
exportFile Blob {..} = sourceFile blobHash blobMediaType blobContent

-- | 'exportFile' for content that need not be a stored blob (yet), given
-- its hash and media type.
sourceFile :: Hash -> Text -> ByteString -> (FilePath, Text, Maybe Text)
sourceFile blobHash blobMediaType blobContent =
  case blobMediaType of
    "text/x-haskell" ->
      let (ps, rest) = span (\l -> "{-#" `T.isPrefixOf` T.stripStart l) (T.lines text)
       in (T.unpack modName <> ".hs", T.unlines (ps ++ ["module " <> modName <> " where", ""] ++ rest), Nothing)
    "text/typescript" -> (T.unpack modName <> ".ts", text, Nothing)
    "text/css" -> ("C_" <> T.unpack h <> ".css", T.replace "C_SELF" ("C_" <> h) text, Nothing)
    mt -> (T.unpack h <> extFor mt, "", Just mt)
  where
    h = unHash blobHash
    modName = "M_" <> h
    text = TE.decodeUtf8Lenient blobContent
    extFor = \case
      "image/png" -> ".png"
      "image/jpeg" -> ".jpg"
      "image/svg+xml" -> ".svg"
      "image/gif" -> ".gif"
      "image/webp" -> ".webp"
      "application/json" -> ".json"
      "text/plain" -> ".txt"
      "text/html" -> ".html"
      _ -> ".bin"

-- | Instructions for the inferior agent about how to write a declaration
-- of the given content type.
languageGuide :: ContentType -> Text
languageGuide = \case
  HaskellValue ->
    T.unlines
      [ "Write exactly one top-level Haskell value named `x`, with a type signature."
      , "Refer to other cells' values as `M_<hash>.x` and their types as `M_<hash>.T`;"
      , "the qualified imports for those are generated for you (do not write them)."
      , "You may add LANGUAGE pragmas at the top and imports from the packages listed"
      , "in the task's `haskell_packages`; no other packages are available."
      , "Do not write a `module` header."
      ]
  HaskellType ->
    T.unlines
      [ "Write exactly one top-level Haskell type named `T` (data, newtype, type synonym or class)."
      , "Refer to other cells' types as `M_<hash>.T` and values as `M_<hash>.x`;"
      , "the qualified imports for those are generated for you (do not write them)."
      , "You may add LANGUAGE pragmas at the top, deriving clauses, and imports from the"
      , "packages listed in the task's `haskell_packages`; no other packages are available."
      , "Do not write a `module` header."
      ]
  TypeScriptValue ->
    T.unlines
      [ "Write exactly one exported TypeScript value named `x`: `export const x = ...` or `export function x(...)`."
      , "Refer to other cells' values as `M_<hash>.x` and their types as `M_<hash>.T`;"
      , "the `import * as M_<hash>` lines are generated for you (do not write them)."
      ]
  TypeScriptType ->
    T.unlines
      [ "Write exactly one exported TypeScript type named `T`: `export type T = ...` or `export interface T {...}`."
      , "Refer to other cells' types as `M_<hash>.T`;"
      , "the `import * as M_<hash>` lines are generated for you (do not write them)."
      ]
  CssDecl ->
    T.unlines
      [ "Write CSS rules for this declaration. Prefix every class you define with `C_SELF`"
      , "(e.g. `.C_SELF_button { ... }`); it is replaced by this blob's own prefix on export."
      , "Refer to classes of other cells with their prefix `C_<hash>` (e.g. `.C_<hash>_card`)."
      ]
