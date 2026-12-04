{-# Language QuasiQuotes, TemplateHaskell #-}
{-|
Module      : Main
Description : Day 4 solution
Copyright   : (c) Eric Mertens, 2026
License     : ISC
Maintainer  : emertens@gmail.com

<https://adventofcode.com/2026/day/4>

-}
module Main where

import Data.List ( transpose )
import Data.Maybe ( catMaybes )

import Advent ( format, chunks, same, stageTH )

data W = Wr | Wo | Wy | Wg | Wb | Wv
  deriving (Eq, Show, Ord, Enum)

stageTH

-- | >>> :main
-- 7904
-- 1613
main :: IO ()
main =
    do
    input <- [format|2026 4 ((@W|%?)*%n)*|]
    print (sum (map solve input))
    print (solve (concat input))

solve :: [Maybe W] -> Int
solve = solve' 1

solve' :: Int -> [Maybe W] -> Int
solve' n input
  | validLength input n = n
  | otherwise = solve' (n + 1) input

validLength :: [Maybe W] -> Int -> Bool
validLength xs n = all (same . catMaybes) (transpose (chunks n xs))
