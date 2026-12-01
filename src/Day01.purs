module Day01 where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, product)
import Data.Int (fromString)
import Data.List (List)
import Data.List as List
import Data.Map (Map)
import Data.Map as Map
import Data.String (Pattern(..), split)
import Data.Tuple (Tuple, fst, snd)
import Effect (Effect)
import Effect.Console (logShow)
import Node.Encoding as Encoding
import Node.FS.Sync (readTextFile)

solve :: Effect Unit
solve = do
  content <- readTextFile Encoding.UTF8 "input/day01-1.txt"
  logShow $ prod3 $ freqElems content
  logShow $ prod3 $ List.reverse $ freqElems content
  where
  freqElems s = List.sortBy (\a b -> compare (snd b) (snd a)) $ elems $ frequencies $ Array.mapMaybe fromString $ lines s
  prod3 l = product $ map fst $ List.take 3 l

lines :: String -> Array String
lines = split (Pattern "\n")

elems :: forall k v. Map k v -> List (Tuple k v)
elems = Map.toUnfoldable

frequencies :: Array Int -> Map Int Int
frequencies = foldl (\m v -> Map.insertWith add v 1 m) Map.empty
