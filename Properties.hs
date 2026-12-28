module Main (main) where

import Data.List (transpose)
import Data.Ratio ((%))
import Test.QuickCheck
import RowReduction
import MatrixOps

-- A random fraction, like -3/4.
genEntry :: Gen Rational
genEntry = do
  top    <- choose (-5, 5)
  bottom <- choose (1, 4)
  return (top % bottom)

-- A random matrix, from 1x1 up to 5x5.
genMatrix :: Gen Matrix
genMatrix = do
  rows <- choose (1, 5)
  cols <- choose (1, 5)
  vectorOf rows (vectorOf cols genEntry)

-- Doing rref to something already in RREF changes nothing.
prop_rrefTwice :: Matrix -> Bool
prop_rrefTwice m = fst (rref reduced) == reduced
  where
    reduced = fst (rref m)

-- A matrix and its transpose have the same rank.
prop_rankTranspose :: Matrix -> Bool
prop_rankTranspose m = rank m == rank trans
  where
    trans = transpose m

main :: IO ()
main = do
  quickCheck (forAll genMatrix prop_rrefTwice)
  quickCheck (forAll genMatrix prop_rankTranspose)
