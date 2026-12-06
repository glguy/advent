{-# Language QuasiQuotes, ImportQualifiedPost #-}
{-|
Module      : Main
Description : Day 6 solution
Copyright   : (c) Eric Mertens, 2026
License     : ISC
Maintainer  : emertens@gmail.com

<https://adventofcode.com/2026/day/6>

-}
module Main where

import Data.List (tails, findIndex, intersect, delete)
import Data.Map (Map)
import Data.Map qualified as Map
import Text.Printf

import Advent
import Advent.Coord
import Advent.Memo
import Advent.Search

main :: IO ()
main =
    do
    input <- [format|2026 6 (%d-%d&,%n)*|]
    let input' = complete (Map.fromList input)

    let c0:cs = Map.keys (Map.filter isCorner input')
    let pass1 = layers input' [] [c0]
    let [c1] = last pass1
    let [c2,_] = delete c1 cs
    let pass2 = layers input' [] [c2]

    let [center] = intersect (middle pass1) (middle pass2)
    print center

    let toDiag x = C a b
          where
            Just a = findIndex (x `elem`) pass1
            Just b = findIndex (x `elem`) pass2

    let points = [(C 47 30, toDiag 1)
                 ,(C 29 59, toDiag 2)
                 ,(C 56 35, toDiag 3)
                 ]

    let [C dr dc] =
          [ t (toDiag 2026 - toDiag 1)
          | t <- transforms
          , and
            [ coordRow dp + coordCol dp == coordCol dd &&
              coordRow dp - coordCol dp == coordRow dd
              | (p1,d1):ys <- tails points
              , (p2,d2) <- ys
              , let dp = p2 - p1
              , let dd = t (d2 - d1)
            ]
          ]
    let d = C ((dr+dc)`div`2) ((dc-dr)`div`2)
    let C r c = fst (head points) + d
    printf "%d,%d" r c

transforms :: [Coord -> Coord]
transforms =
  [ f . g
  | f <- [id, invert]
  , g <- [id, turnLeft, turnRight, turnAround]
  ]

isCorner :: [Int] -> Bool
isCorner xs = 2 == length xs

layers :: Map Int [Int] -> [Int] -> [Int] -> [[Int]]
layers _ _ [] = []
layers input prev xs = xs : layers input xs xs'
  where
    xs' = ordNub
      [y | x <- xs
      , y <- input Map.! x
      , y `notElem` prev
      ]

middle :: [a] -> a
middle xs = xs !! (length xs `div` 2)

complete :: Map Int [Int] -> Map Int [Int]
complete xs = Map.unionsWith (++) (xs : [ Map.singleton v [k] | (k, vs) <- Map.assocs xs, v <- vs])
