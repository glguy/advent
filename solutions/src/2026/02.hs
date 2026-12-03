{-# Language QuasiQuotes, TemplateHaskell, ImportQualifiedPost #-}
{-|
Module      : Main
Description : Day 2 solution
Copyright   : (c) Eric Mertens, 2026
License     : ISC
Maintainer  : emertens@gmail.com

<https://adventofcode.com/2026/day/2>

-}
module Main where

import Data.Foldable (maximumBy)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Ord (comparing)

import Advent (format, counts, stageTH)

data W = Wr | Wo | Wy | Wg | Wb | Wv
  deriving (Eq, Show, Ord, Enum)

stageTH

-- | >>> :main
-- 3660
-- 6067
main :: IO ()
main =
    do
    input <- [format|2026 2 @W*%n|]
    print (part1 0 input)
    print (part2 0 (counts input))

step :: Int -> W -> Int
step here x = here + d'
  where
    i = fromEnum x
    d = (i - here) `mod` 6
    d' = if d == 0 then 6 else d

part1 :: Int -> [W] -> Int
part1 = foldl step

part2 :: Int -> Map W Int -> Int
part2 here xs
  | Map.null xs = here
  | otherwise = snd
      (maximumBy (comparing fst)
        [ (here', part2 (here' + (v-1) * 6) xs')
          | (k,v) <- Map.assocs xs
          , let here' = step here k
          , let xs' = Map.delete k xs
          ])
