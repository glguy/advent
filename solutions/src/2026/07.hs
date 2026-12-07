{-# Language QuasiQuotes, BlockArguments, LambdaCase, ImportQualifiedPost #-}
{-|
Module      : Main
Description : Day 7 solution
Copyright   : (c) Eric Mertens, 2026
License     : ISC
Maintainer  : emertens@gmail.com

<https://adventofcode.com/2026/day/7>

-}
module Main where

import Data.Foldable
import Data.Map qualified as Map
import Data.SBV
import Text.Printf

import Advent

main :: IO ()
main =
    do
    input <- [format|2026 7 (%s is (between %s and %s|(%+|)%d,(%+|)%d from %s|at %d,%d)%n)*|]

    let names = ordNub
          [ n
          | (x, y) <- input
          , n <- x : case y of
                  Left (Left (l,r)) -> [l,r]
                  Left (Right (_,_,m)) -> [m]
                  Right _ -> []
          ]
    
    SatResult sln <- sat do
      locs <- sequence (Map.fromList [(n, (,) <$> free (n ++ "_y") <*> free (n ++ "_x")) | n <- names])
      for_ input \case
          (n, Right (y, x)) ->
              constrain ((locs Map.! n) .== (fromIntegral y :: SReal, fromIntegral x :: SReal))
          (n, Left (Right (dy, dx, s))) ->
            do constrain (ny .== fromIntegral dy + sy)
               constrain (nx .== fromIntegral dx + sx)
            where
              (ny,nx) = locs Map.! n
              (sy,sx) = locs Map.! s
            
          (n, Left (Left (l,r))) ->
            do constrain (ry .== ny + ny - ly)
               constrain (rx .== nx + nx - lx)
            where
              (ny,nx) = locs Map.! n
              (ly,lx) = locs Map.! l
              (ry,rx) = locs Map.! r

    let get n =
          case getModelValue n sln of
            Just (AlgRational True r) -> truncate r :: Integer
            _ -> error "bad model"

    printf "%d,%d\n" (get "SHOVEL_y") (get "SHOVEL_x")
    printf "%d,%d\n" (get "X_y") (get "X_x")
