module Day03 where

import Prelude

import Data.Array ((..))
import Data.Array as Array
import Data.Foldable (sum)
import Data.Maybe (Maybe(..))
import Data.Set (Set)
import Data.Set as Set
import Data.String.CodeUnits (toCharArray)
import Data.Tuple (Tuple(..), fst, snd)
import Effect (Effect)
import Effect.Console (logShow)
import Node.Encoding as Encoding
import Node.FS.Sync (readTextFile)
import Utils (lines)

solve :: Effect Unit
solve = do
  forest <- map parseRow <$> lines <$> readTextFile Encoding.UTF8 "input/day03-1.txt"
  logShow $ calc forest
  logShow $ (_ / 2) $ Array.length $ Array.filter (checkForSquare (allPoints forest)) $ uniquePairs $ pointList forest
  where
  pointList f = Array.concatMap (\(Tuple s y) -> map (\x -> Tuple x y) $ Array.fromFoldable s) $ enumerate f
  allPoints f = Set.fromFoldable $ pointList f

-- assumes the provided tuple is an edge of a square
-- counts every square twice, each square provides 4 edges, 2 of which have the correct orientation to satisfy the rotation
checkForSquare :: Set (Tuple Int Int) -> (Tuple (Tuple Int Int) (Tuple Int Int)) -> Boolean
checkForSquare points (Tuple (Tuple x1 y1) (Tuple x2 y2)) = Set.member corner1 points && Set.member corner2 points
  where
  rot = Tuple (y1 - y2) (x2 - x1)
  corner1 = Tuple (x1 + fst rot) (y1 + snd rot)
  corner2 = Tuple (x2 + fst rot) (y2 + snd rot)

enumerate :: forall a. Array a -> Array (Tuple a Int)
enumerate x = Array.zip x $ 0 .. Array.length x

parseRow :: String -> Set Int
parseRow s = Set.fromFoldable $ map snd $ Array.filter (fst >>> (==) '#') $ enumerate arr
  where
  arr = toCharArray s

uniquePairs :: forall a. Array a -> Array (Tuple a a)
uniquePairs x = do
  (Tuple a i) <- enumerate x
  b <- Array.drop (i + 1) x
  pure $ Tuple a b

calc :: Array (Set Int) -> Int
calc forest = case Array.uncons forest of
  Just { head: f, tail: fs } -> (sum $ map (\(Tuple t i) -> squares (Tuple f t) (i + 1)) $ enumerate fs) + calc fs
  Nothing -> 0

squares :: (Tuple (Set Int) (Set Int)) -> Int -> Int
squares (Tuple a b) dist = Array.length $ Array.filter ((==) dist) $ map diff $ uniquePairs $ Array.fromFoldable $ Set.intersection a b
  where
  diff (Tuple x y) = y - x -- sets are sorted
