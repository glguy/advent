{-# Language QuasiQuotes, TemplateHaskell, ImportQualifiedPost #-}
{-|
Module      : Main
Description : Day DAY solution
Copyright   : (c) Eric Mertens, 2026
License     : ISC
Maintainer  : emertens@gmail.com

<https://adventofcode.com/2026/day/1>

-}
module Main where

import Data.List (sortBy)
import Data.Map qualified as Map
import Data.Ord (comparing)

import Advent (format, counts)

-- | >>> :main
-- 76923790
-- 117046800
main :: IO ()
main =
    do
    input <- [format|2026 1 (%d%n)*|]
    let byFrequency = map fst (sortBy (comparing snd) (Map.assocs (counts input)))
    print (product (take 3 (reverse byFrequency)))
    print (product (take 3 byFrequency))
