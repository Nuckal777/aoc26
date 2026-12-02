module Day02 where

import Prelude

import Data.Array ((:))
import Data.Array as Array
import Data.Foldable (class Foldable, foldl, sum)
import Data.Map as Map
import Data.Maybe (Maybe, maybe)
import Data.Set (Set)
import Data.Set as Set
import Data.String (trim)
import Data.String.CodeUnits (toCharArray)
import Data.Tuple (Tuple(..), fst, snd)
import Effect (Effect)
import Effect.Class.Console (logShow)
import Node.Encoding as Encoding
import Node.FS.Sync (readTextFile)
import Utils (frequencies)

solve :: Effect Unit
solve = do
  prog <- toCharArray <$> trim <$> readTextFile Encoding.UTF8 "input/day02-0.txt"
  logShow $ sum $ map (\a -> diffPos (fst a) (snd a)) $ Array.zip (input prog) (Array.drop 1 $ input prog)
  logShow $ (+) (transitions prog) $ sum $ map (\v -> 6 * (v - 1)) $ Map.values $ frequencies prog
  where
  input s = Array.mapMaybe toPos $ 'r' : s
  transitions p = (maximizeTransitions (Map.keys $ frequencies p) 'r' 0)

toPos :: Char -> Maybe Int
toPos c = Array.findIndex ((==) c) $ toCharArray "roygbv"

diffPos :: Int -> Int -> Int
diffPos x y = let d = y - x in if d > 0 then d else 6 + d

maximizeDiff :: forall f. Foldable f => f Char -> Char -> Tuple Char Int
maximizeDiff avail cur = foldl (\a c -> if safeDiff c > snd a then Tuple c (safeDiff c) else a) (Tuple ' ' (-9999)) avail
  where
  safeDiff c = maybe (-9999) identity $ maybeDiff c
  maybeDiff c = do
    pos1 <- toPos cur
    pos2 <- toPos c
    pure $ diffPos pos1 pos2

maximizeTransitions :: Set Char -> Char -> Int -> Int
maximizeTransitions s _ v | Set.isEmpty s = v
maximizeTransitions s c v = let (Tuple next diff) = maximizeDiff s c in maximizeTransitions (Set.delete next s) next (v + diff)
