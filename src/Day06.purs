module Day06 where

import Prelude

import Control.Monad.State (State, evalState, get, put)
import Data.Array ((..), (:))
import Data.Array as Array
import Data.Foldable (minimum, minimumBy)
import Data.Int (fromString)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set (Set)
import Data.Set as S
import Data.Set as Set
import Data.String (Pattern(..))
import Data.String as String
import Data.Traversable (foldl, traverse)
import Data.Tuple (Tuple(..), fst, snd)
import Effect (Effect)
import Effect.Console (logShow)
import Node.Encoding as Encoding
import Node.FS.Sync (readTextFile)
import Utils (lines, uniquePairs)

solve :: Effect Unit
solve = do
  content <- graph <$> lines <$> readTextFile Encoding.UTF8 "input/day06-1.txt"
  logShow $ minLenCornerRoute content
  logShow $ Array.index (fromMaybe [] $ Array.index (grid content) (halfSideLen content)) (halfSideLen content)
  where
  graph s = foldl insertBothWays Map.empty $ Array.mapMaybe parseRow s
  grid g = evalState (Array.foldM (\acc _ -> appendNextRow acc) [ minLenCornerRoute g ] (1 .. (sideLen g - 1))) g
  halfSideLen g = (sideLen g - 1) / 2

appendNextRow :: Array (Array Int) -> State (Map Int (Set Int)) (Array (Array Int))
appendNextRow arr = do
  g <- get
  put $ dropFromGraph g $ fromMaybe [] $ Array.head arr
  g2 <- get
  pure $ (map (\id -> findConnecting g2 id) $ fromMaybe [] $ Array.head arr) : arr

findConnecting :: Map Int (Set Int) -> Int -> Int
findConnecting g id = fromMaybe (-1) $ map fst $ Array.find (\t -> S.member id (snd t)) $ Map.toUnfoldable g

dropFromGraph :: Map Int (Set Int) -> Array Int -> Map Int (Set Int)
dropFromGraph = foldl (\acc val -> Map.delete val acc)

sideLen :: Map Int (Set Int) -> Int
sideLen g = fromMaybe (-1) $ minimum $ map (route g >>> Array.length) $ uniquePairs $ corners g

minLenCornerRoute :: Map Int (Set Int) -> Array Int
minLenCornerRoute g = fromMaybe [] $ minimumBy (\a b -> compare (Array.length a) (Array.length b)) $ map (route g) $ uniquePairs $ corners g

corners :: Map Int (Set Int) -> Array Int
corners g = map fst $ Array.filter (\t -> 2 == Set.size (snd t)) $ Map.toUnfoldable g

parseRow :: String -> Maybe (Tuple Int (Array Int))
parseRow s = do
  start <- splitted Array.!! 0
  dests <- splitted Array.!! 1
  x <- parseStart start
  y <- parseDest dests
  pure $ Tuple x y
  where
  splitted = String.split (Pattern "-") s
  parseStart x = fromString x
  parseDest x = traverse fromString $ String.split (Pattern ",") x

insertBothWays :: Map Int (Set Int) -> Tuple Int (Array Int) -> Map Int (Set Int)
insertBothWays m (Tuple s ds) = backward $ forward m
  where
  forward x = foldl (\acc val -> Map.insertWith (Set.union) s (Set.singleton val) acc) x ds
  backward x = foldl (\acc val -> Map.insertWith (Set.union) val (Set.singleton s) acc) x ds

route :: Map Int (Set Int) -> Tuple Int Int -> Array Int
route graph (Tuple s d) = bfs graph Set.empty [ Tuple s [ s ] ] d

bfs :: Map Int (Set Int) -> Set Int -> Array (Tuple Int (Array Int)) -> Int -> Array Int
bfs graph seen stack target = case Array.uncons stack of
  Nothing -> []
  Just { head: head, tail: tail } -> if fst head == target then snd head else if Set.member (fst head) seen then bfs graph seen tail target else bfs graph (updatedSeen (fst head)) (tail <> updatedStack head) target
  where
  updatedSeen id = Set.insert id seen
  updatedStack (Tuple id r) = map (\neigh -> Tuple neigh (neigh : r)) $ Array.fromFoldable $ fromMaybe Set.empty $ Map.lookup id graph

point1 :: Tuple Int Int
point1 = Tuple 47 30

point2 :: Tuple Int Int
point2 = Tuple 29 59

point3 :: Tuple Int Int
point3 = Tuple 56 35
