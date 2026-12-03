{-# Language ImportQualifiedPost #-}
{-|
Module      : Main
Description : 3 3 solution
Copyright   : (c) Eric Mertens, 2026
License     : ISC
Maintainer  : emertens@gmail.com

<https://adventofcode.com/2026/3/3>

-}
module Main where

import Data.Foldable ( toList )
import Data.List ( tails )
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set

import Advent ( getInputMap )
import Advent.Coord ( Coord(..), coordCol, turnLeft )

-- | >>> :main
-- 309
-- 1321
main :: IO ()
main =
    do
    input <- Map.keysSet . Map.filter ('#' ==) <$> getInputMap 2026 3

    let maxCol = maximum (map coordCol (toList input))

    print (length [ ()
                  | p <- toList input
                  , dy <- [1..maxCol]
                  , is_square input p (C dy 0)
                  ])

    print (length [ ()
                  | p : input' <- tails (toList input)
                  , q <- input'
                  , coordCol p < coordCol q -- avoids double counting
                  , is_square input p (q - p)
                  ])

is_square :: Set Coord -> Coord -> Coord -> Bool
is_square input p v =
  Set.member (p + v)      input &&
  Set.member (p + v')     input &&
  Set.member (p + v + v') input
  where
    v' = turnLeft v
