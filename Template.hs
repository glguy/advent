{-# Language QuasiQuotes, TemplateHaskell, BlockArguments, LambdaCase, ImportQualifiedPost #-}
{-# OPTIONS_GHC -w #-}
{-|
Module      : Main
Description : Day DAY solution
Copyright   : (c) Eric Mertens, YEAR
License     : ISC
Maintainer  : emertens@gmail.com

<https://adventofcode.com/YEAR/day/DAY>

-}
module Main where

import Data.Array.Unboxed
import Data.Foldable
import Data.List
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Traversable

import Advent
import Advent.Coord
import Advent.Memo
import Advent.Search
import System.Environment (withArgs)


main :: IO ()
main =
  -- withArgs ["/Users/emertens/Source/advent/example.txt"]
    do
    input <- [format|YEAR DAY (%s%n)*|]
    print input
