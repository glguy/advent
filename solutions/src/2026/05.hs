{-# Language QuasiQuotes #-}
{-|
Module      : Main
Description : Day 5 solution
Copyright   : (c) Eric Mertens, 2026
License     : ISC
Maintainer  : emertens@gmail.com

<https://adventofcode.com/2026/day/5>

-}
module Main where

import Control.Monad (foldM, replicateM)
import Data.Char (digitToInt)
import Numeric (showOct)

import Advent (format, ordNub)
import Advent.Search (dfs)

eval :: String -> Int -> Int
eval [d]            x = x * 10 + digitToInt d
eval ['*',d]        x = x * digitToInt d
eval ['/',d]        x = x `div` digitToInt d
eval [a,'-','>',b]  x = read [if y == a then b else y | y <- show x]
eval "oct"          x = read (showOct x "")
eval "bksp"         x = x `div` 10

main :: IO ()
main =
    do
    input <- [format|2026 5 ([%s])& %n|]
    let ops = map eval input
    print (sum (ordNub (concat (take 4 (iterate (\xs -> [f x | f <- ops, x <- xs]) [0])))))
    print (sum (dfs (\x -> [x' | f <- ops, let x' = f x, x' <= 9999]) 0))
