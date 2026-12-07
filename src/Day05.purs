module Day05 where

import Prelude

import Data.Array as Array
import Data.Int (decimal, fromString, octal, toStringAs)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Set (Set)
import Data.Set as Set
import Data.String (Replacement(..), codePointFromChar)
import Data.String as String
import Data.String.Pattern (Pattern(..))
import Data.Traversable (foldl, sum, traverse)
import Data.Tuple (Tuple(..), fst)
import Effect (Effect)
import Effect.Console (logShow)
import Node.Encoding as Encoding
import Node.FS.Sync (readTextFile)

data Button = Append Int | Multiply Int | Divide Int | Replace Int Int | Octal | Backspace

instance showButton :: Show Button where
  show (Append x) = "Append " <> show x
  show (Multiply x) = "Multiply " <> show x
  show (Divide x) = "Divide " <> show x
  show (Replace x y) = "Replace " <> show x <> "->" <> show y
  show (Octal) = "Octal"
  show (Backspace) = "Backspace"

solve :: Effect Unit
solve = do
  content <- String.trim <$> readTextFile Encoding.UTF8 "input/day05-1.txt"
  logShow $ sum $ Set.fromFoldable $ map evalButtons $ generateUpTo3 $ parseButtons content
  logShow $ sum $ fst $ bfs Set.empty [ 0 ] (parseButtons content)

cartesianProduct :: forall a. Array a -> Array (Array a)
cartesianProduct arr = do
  x <- arr
  y <- arr
  pure $ [ x, y ]

generate3 :: forall a. Array a -> Array (Array a)
generate3 arr = do
  x <- arr
  y <- arr
  z <- arr
  pure $ [ x, y, z ]

generateUpTo3 :: forall a. Array a -> Array (Array a)
generateUpTo3 arr = map Array.singleton arr <> cartesianProduct arr <> generate3 arr

parseButtons :: String -> Array Button
parseButtons s = Array.mapMaybe parseButton $ map trimBraces $ String.split (Pattern " ") s

trimBraces :: String -> String
trimBraces s = String.takeWhile ((/=) (codePointFromChar ']')) $ String.drop 1 s

parseButton :: String -> Maybe Button
parseButton s | String.startsWith (Pattern "*") s = map Multiply $ fromString $ String.drop 1 s
parseButton s | String.startsWith (Pattern "/") s = map Divide $ fromString $ String.drop 1 s
parseButton s | String.contains (Pattern "->") s = case traverse fromString $ String.split (Pattern "->") s of
  Just arr -> case arr Array.!! 0 of
    Nothing -> Nothing
    Just x -> map (Replace x) $ arr Array.!! 1
  Nothing -> Nothing
parseButton s | s == "oct" = Just Octal
parseButton s | s == "bksp" = Just Backspace
parseButton s = map Append $ fromString s

applyButton :: Int -> Button -> Int
applyButton i (Append x) = i * 10 + x
applyButton i (Multiply x) = i * x
applyButton i (Divide x) = i / x
applyButton i (Replace x y) = fromMaybe (-1) $ fromString $ String.replaceAll (Pattern $ toDecStr x) (Replacement $ toDecStr y) $ toDecStr i
  where
  toDecStr = toStringAs decimal
applyButton i Octal = fromMaybe (-1) $ fromString $ toStringAs octal i
applyButton i Backspace = i / 10

evalButtons :: Array Button -> Int
evalButtons = foldl applyButton 0

bfs :: Set Int -> Array Int -> Array Button -> Tuple (Set Int) (Array Int)
bfs seen stack btns = case Array.uncons stack of
  Nothing -> Tuple seen stack
  Just { head: head, tail: tail } -> if Set.member head seen then bfs seen tail btns else bfs (Set.insert head seen) (tail <> next head) btns
  where
  next val = map (cappedApplyButton val) btns
  cappedApplyButton i btn = let out = applyButton i btn in if out > 9999 then i else out
