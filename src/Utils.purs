module Utils where

import Prelude

import Data.Foldable (class Foldable, foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.String (Pattern(..), split, trim)

lines :: String -> Array String
lines = trim >>> split (Pattern "\n")

frequencies :: forall f a. Foldable f => Ord a => f a -> Map a Int
frequencies = foldl (\m v -> Map.insertWith add v 1 m) Map.empty
