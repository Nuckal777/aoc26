module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (sequence_)
import Data.Int (fromString)
import Data.Maybe (Maybe(..), maybe)
import Day01 as Day01
import Day02 as Day02
import Day03 as Day03
import Day04 as Day04
import Day05 as Day05
import Day06 as Day06
import Effect (Effect)
import Effect.Console (log)
import Node.Process (argv)

main :: Effect Unit
main = do
  args <- argv
  case Array.head (Array.drop 2 args) of
    Nothing -> sequence_ solutions
    Just v -> case fromString v of
      Just idx -> maybe (log "no solution found") identity $ solutions Array.!! (idx - 1)
      Nothing -> log "not a number"
  where
  solutions = [ Day01.solve, Day02.solve, Day03.solve, Day04.solve, Day05.solve, Day06.solve ]
