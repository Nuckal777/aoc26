module Utils where

import Prelude

import Data.Foldable (class Foldable, foldl)
import Data.Map (Map)
import Data.Map as Map

frequencies :: forall f a. Foldable f => Ord a => f a -> Map a Int
frequencies = foldl (\m v -> Map.insertWith add v 1 m) Map.empty
