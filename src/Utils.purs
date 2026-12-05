module Utils where

import Prelude

import Data.Array ((..))
import Data.Array as Array
import Data.Foldable (class Foldable, foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.String (Pattern(..), split, trim)
import Data.Tuple (Tuple(..))

lines :: String -> Array String
lines = trim >>> split (Pattern "\n")

frequencies :: forall f a. Foldable f => Ord a => f a -> Map a Int
frequencies = foldl (\m v -> Map.insertWith add v 1 m) Map.empty

enumerate :: forall a. Array a -> Array (Tuple a Int)
enumerate x = Array.zip x $ 0 .. Array.length x

uniquePairs :: forall a. Array a -> Array (Tuple a a)
uniquePairs x = do
  (Tuple a i) <- enumerate x
  b <- Array.drop (i + 1) x
  pure $ Tuple a b
