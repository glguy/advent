{-# Language ImportQualifiedPost, BlockArguments #-}
{-|
Module      : Main
Description : Day 3 solution
Copyright   : (c) Eric Mertens, 2026
License     : ISC
Maintainer  : emertens@gmail.com

<https://adventofcode.com/2026/day/3>

-}
module Main where

import Data.Foldable ( toList )
import Data.List ( tails )
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set

import Advent ( getInputMap, countBy )
import Advent.Coord ( Coord(..), coordRow, coordCol, turnRight )

-- | >>> :main
-- 309
-- 1321
main :: IO ()
main =
    do
    input <- getInputMap 2026 3
    let trees = Map.keysSet (Map.filter ('#' ==) input)

    let countSquares =
          countBy \(p, q) ->
            let v = turnRight (q - p)
            in Set.member (p + v) trees
            && Set.member (q + v) trees

    print (countSquares
      [ (p, q)
      | p : qs <- tails (toList trees)
      , q <- takeWhile (\x -> coordRow x == coordRow p) qs
      ])

    print (countSquares
      [ (p, q)
      | p : qs <- tails (toList trees)
      , q <- qs
      , coordCol p < coordCol q -- avoids double counting
      ])
