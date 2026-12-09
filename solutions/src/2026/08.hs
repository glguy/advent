{-# Language QuasiQuotes #-}
{-|
Module      : Main
Description : Day 8 solution
Copyright   : (c) Eric Mertens, 2026
License     : ISC
Maintainer  : emertens@gmail.com

<https://adventofcode.com/2026/day/8>

>>> :main + "Seed: abcde\nPassword start: 60\nPassword length: 8\n"
dceacbed
edebcaac

-}
module Main where

import Advent (format)

-- | >>> :main
-- rdmrwmhvrwbqhvrd
-- dmbqrvrdmbqhvwrd
main :: IO ()
main =
    do
    (seed, start, len) <- [format|2026 8
      Seed: %s%n
      Password start: %d%n
      Password length: %d%n|]
    let go x = putStrLn (map (compute seed) (take len (enumFrom (x - 1))))
    go start
    go (start + 100000000000000)

pickGen :: Int -> Int
pickGen x = truncate ((sqrt (1 + 8 * fromIntegral x) - 1) / 2 :: Double)
-- (gen^2 + gen)/2 == x

genSize :: Int -> Int
genSize x = x * (x + 1) `div` 2

-- | Compute the character in the password string at a 0-based index
compute :: String -> Int -> Char
compute seed i
  | i < length seed = seed !! i
  | otherwise = compute seed k
  where
    -- The generations preceding this index
    gen = pickGen (i - length seed)
    -- The index that this element is selected from
    k = length seed + genSize gen + 2 * gen - i
