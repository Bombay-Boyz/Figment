{- | Turning flat @(key path, value)@ pairs (environment variables, CLI
arguments, keyed defaults) into a nested dictionary, reporting every
conflict instead of silently dropping data.
-}
module Figment.Internal.Nest (
    Duplicates (..),
    nest,
    withinLimits,
) where

import Data.Foldable (toList)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)

import Figment.Error
import Figment.Limits
import Figment.Path
import Figment.Value

-- | What to do when two entries set exactly the same key.
data Duplicates
    = -- | later entries override earlier ones (CLI convention)
      LastWins
    | -- | report 'DuplicateKey'
      RejectDuplicates

data Entry
    = Leaf !Text !Value
    | Branch !Text !(Map Text Entry)

{- | @nest policy entries@, where each entry is
@(original name, key segments, value)@. The original name (e.g.
@APP_DB\__HOST@) is used in conflict messages.
-}
nest :: Duplicates -> [(Text, [Text], Value)] -> Either ConfigErrors Dict
nest policy entries =
    let (tree, errs) = foldl' step (Map.empty, []) entries
     in case fromErrorList (reverse errs) of
            Just es -> Left es
            Nothing -> Right (Map.map toValue tree)
  where
    step (tree, errs) (name, ks, v) = case insert root name ks v tree of
        Left e -> (tree, e : errs)
        Right tree' -> (tree', errs)

    insert _ _ [] _ tree = Right tree
    insert path name [k] v tree = case Map.lookup k tree of
        Nothing -> Right (Map.insert k (Leaf name v) tree)
        Just (Leaf other _) -> case policy of
            LastWins -> Right (Map.insert k (Leaf name v) tree)
            RejectDuplicates ->
                Left (atPath (path /. k) (configError (DuplicateKey (other <> " and " <> name))))
        Just (Branch other _) ->
            Left (atPath (path /. k) (configError (KeyConflict name other)))
    insert path name (k : ks) v tree = case Map.lookup k tree of
        Nothing -> do
            sub <- insert (path /. k) name ks v Map.empty
            Right (Map.insert k (Branch name sub) tree)
        Just (Branch first sub) -> do
            sub' <- insert (path /. k) name ks v sub
            Right (Map.insert k (Branch first sub') tree)
        Just (Leaf other _) ->
            Left (atPath (path /. k) (configError (KeyConflict other name)))

    toValue (Leaf _ v) = v
    toValue (Branch _ m) = mkValue (Dict (Map.map toValue m))

{- | Check a finished dictionary against the limits: nesting (the root
dictionary is depth 1) and the number of values below the root. The
parsers enforce these while they build a tree; sources that assemble one
from many small pieces (environment variables, arguments, files) need
this check on the whole, because each piece can be within the limits
while the sum is not.
-}
withinLimits :: Limits -> Dict -> Either ConfigErrors Dict
withinLimits lim d
    | depth d > maxDepth lim = Left (single (configError (DepthExceeded (maxDepth lim))))
    | count d > maxNodes lim = Left (single (configError (TooManyNodes (maxNodes lim))))
    | otherwise = Right d
  where
    depth m = 1 + maximum (0 : map (depthOf . valueNode) (Map.elems m))
    depthOf = \case
        Dict m -> depth m
        Array xs -> 1 + maximum (0 : map (depthOf . valueNode) (toList xs))
        _ -> 0
    count m = sum (map (countOf . valueNode) (Map.elems m))
    countOf n =
        1 + case n of
            Dict m -> count m
            Array xs -> sum (map (countOf . valueNode) (toList xs))
            _ -> 0
