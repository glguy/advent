{-# Language TypeOperators, MultiParamTypeClasses #-}
{-|
Module      : Advent.Group
Description : Support for abstract algebraic groups
Copyright   : (c) Eric Mertens, 2021
License     : ISC
Maintainer  : emertens@gmail.com

-}
module Advent.Group
  ( Group(inverse)
  ) where

import Data.Semigroup (Sum(Sum), Product(Product))

class Monoid a => Group a where
  inverse :: a -> a

instance Num a => Group (Sum a) where
  inverse (Sum n) = Sum (negate n)

instance Fractional a => Group (Product a) where
  inverse (Product n) = Product (recip n)
