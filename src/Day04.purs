module Day04 where

import Prelude

import Data.Array as Array
import Data.Foldable (sum)
import Data.Maybe (Maybe(..))
import Data.Set as Set
import Data.String (joinWith)
import Data.String.CodeUnits (toCharArray)
import Data.Tuple (Tuple(..), fst, snd)
import Effect (Effect)
import Effect.Console (logShow)
import Node.Encoding as Encoding
import Node.FS.Sync (readTextFile)
import Utils (enumerate, lines, uniquePairs)

solve :: Effect Unit
solve = do
  patterns <- lines <$> readTextFile Encoding.UTF8 "input/day04-1.txt"
  logShow $ sum $ map (minPat 1) $ map prepare patterns
  logShow $ minPat 1 $ prepare $ joinWith "" patterns
  where
  prepare p = map (indicesOf (locations p)) [ 'r', 'o', 'y', 'g', 'b', 'v' ]
  locations p = (parseRow >>> enumerate >>> Array.mapMaybe keepValues) p

indicesOf :: Array (Tuple Char Int) -> Char -> Array Int
indicesOf a c = map snd $ Array.filter (fst >>> (==) c) a

isValidPatLen :: Int -> Array (Array Int) -> Boolean
isValidPatLen dist arr = Array.all (\(Tuple a b) -> Set.isEmpty $ Set.intersection a b) $ uniquePairs $ map modArray arr
  where
  modArray a = Set.fromFoldable $ map (_ `mod` dist) a

minPat :: Int -> Array (Array Int) -> Int
minPat dist arr = if isValidPatLen dist arr then dist else minPat (dist + 1) arr

keepValues :: forall a. Tuple (Maybe a) Int -> Maybe (Tuple a Int)
keepValues (Tuple v i) = case v of
  Just x -> Just (Tuple x i)
  Nothing -> Nothing

parseRow :: String -> Array (Maybe Char)
parseRow s = map relevant $ toCharArray s
  where
  relevant c = Array.find ((==) c) [ 'r', 'o', 'y', 'g', 'b', 'v' ]
