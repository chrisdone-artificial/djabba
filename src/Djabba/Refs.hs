-- | Finding and rewriting references to other cells and blobs inside text.
--
-- References come in these forms:
--
-- * A bare UUIDv4, e.g. @564c2ddc-24a7-43a0-bc5b-a3076fe17040@. Allowed in
--   descriptions (and attributes) of every content type.
--
-- * A prefixed, underscored UUID, e.g. @M_564c2ddc_24a7_43a0_bc5b_a3076fe17040@
--   (Haskell/TypeScript modules, so @M_….x@ and @M_….T@) or
--   @C_564c2ddc_24a7_43a0_bc5b_a3076fe17040@ (CSS class prefix).
--
-- * The realized forms of both of the above, where the UUID is replaced by
--   the sha256 of the blob it realized to: a bare 64-hex hash, or
--   @M_<hash>@ / @C_<hash>@.
module Djabba.Refs
  ( Target (..)
  , RefForm (..)
  , Seg (..)
  , scanRefs
  , renderSeg
  , renderSegs
  , refTargets
  , refUuids
  , refHashes
  , rewriteRefs
  ) where

import Data.Char (isAlphaNum)
import Data.List (nub)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.UUID (UUID)
import Data.UUID qualified as UUID
import Djabba.Types

data Target = TUuid UUID | THash Hash
  deriving stock (Eq, Ord, Show)

-- | How the reference was written: bare, or with a prefix such as @M_@.
data RefForm = Bare | Prefixed Text
  deriving stock (Eq, Show)

data Seg
  = Lit Text
  | Ref RefForm Target
  deriving stock (Eq, Show)

renderSeg :: Seg -> Text
renderSeg = \case
  Lit t -> t
  Ref Bare (TUuid u) -> UUID.toText u
  Ref Bare (THash h) -> unHash h
  Ref (Prefixed p) (TUuid u) -> p <> uuidUnderscored u
  Ref (Prefixed p) (THash h) -> p <> unHash h

renderSegs :: [Seg] -> Text
renderSegs = T.concat . map renderSeg

-- | Split text into literal segments and references. The given prefixes
-- (e.g. @["M_"]@) are recognised in addition to bare UUIDs and hashes.
scanRefs :: [Text] -> Text -> [Seg]
scanRefs prefixes = merge . go Nothing
  where
    go :: Maybe Char -> Text -> [Seg]
    go prev t
      | T.null t = []
      | boundaryBefore prev
      , Just (seg, rest) <- matchAt t =
          seg : go (fmap snd (T.unsnoc (renderSeg seg))) rest
      | otherwise =
          let c = T.head t
           in Lit (T.singleton c) : go (Just c) (T.tail t)

    matchAt :: Text -> Maybe (Seg, Text)
    matchAt t =
      firstJust
        ( [ matchBody (Prefixed p) True r
          | p <- prefixes
          , Just r <- [T.stripPrefix p t]
          ]
            ++ [matchBody Bare False t]
        )

    -- Match a UUID (underscored if prefixed, dashed if bare) or a hash.
    matchBody :: RefForm -> Bool -> Text -> Maybe (Seg, Text)
    matchBody form underscored r =
      firstJust
        [ do
            let (u, rest) = T.splitAt 36 r
                u' = if underscored then T.replace "_" "-" u else u
            if underscored && T.any (== '-') u then Nothing else pure ()
            uuid <- UUID.fromText (T.toLower u')
            if boundaryAfter rest then Just (Ref form (TUuid uuid), rest) else Nothing
        , do
            let (h, rest) = T.splitAt 64 r
            if isHashText h && boundaryAfter rest
              then Just (Ref form (THash (Hash h)), rest)
              else Nothing
        ]

    boundaryBefore = \case
      Nothing -> True
      Just c -> not (isAlphaNum c || c == '_' || c == '-')

    boundaryAfter rest = case T.uncons rest of
      Nothing -> True
      Just (c, _) -> not (isAlphaNum c)

    firstJust = foldr (\m acc -> maybe acc Just m) Nothing

    merge (Lit a : Lit b : xs) = merge (Lit (a <> b) : xs)
    merge (x : xs) = x : merge xs
    merge [] = []

refTargets :: [Seg] -> [Target]
refTargets = nub . mapMaybe (\case Ref _ t -> Just t; Lit _ -> Nothing)

refUuids :: [Seg] -> [UUID]
refUuids segs = [u | TUuid u <- refTargets segs]

refHashes :: [Seg] -> [Hash]
refHashes segs = [h | THash h <- refTargets segs]

-- | Rewrite every reference target, keeping the form it was written in.
-- Returns 'Left' with the first target that could not be rewritten.
rewriteRefs :: (Target -> Maybe Target) -> [Seg] -> Either Target [Seg]
rewriteRefs f = traverse $ \case
  Lit t -> Right (Lit t)
  Ref form t -> maybe (Left t) (Right . Ref form) (f t)
