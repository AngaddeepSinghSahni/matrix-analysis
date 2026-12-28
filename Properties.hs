module Main (main) where

import Data.List (transpose)
import Data.Ratio ((%))
import Test.QuickCheck
import Complex
import Parser
import RowReduction
import MatrixOps
import Subspaces
import Solve
import Checks
import LU

-- A random fraction, like -3/4.
genFraction :: Gen Rational
genFraction = do
  top    <- choose (-5, 5)
  bottom <- choose (1, 4)
  return (top % bottom)

-- A random entry. A third of them are complex, and the rest are real.
genEntry :: Gen Complex
genEntry = do
  a <- genFraction
  b <- frequency [(2, return 0), (1, genFraction)]
  return (Complex a b)

-- A random matrix, from 1x1 up to 5x5.
genMatrix :: Gen Matrix
genMatrix = do
  rows <- choose (1, 5)
  cols <- choose (1, 5)
  vectorOf rows (vectorOf cols genEntry)

-- A random square matrix, from 1x1 up to 4x4.
-- About a third of the time, the last row is 2x the first row,
-- so we get plenty of matrices with no inverse.
genSquare :: Gen Matrix
genSquare = do
  n        <- choose (1, 4)
  rows     <- vectorOf n (vectorOf n genEntry)
  singular <- frequency [(1, return True), (2, return False)]
  return (if singular
            then take (n - 1) rows ++ map (map (* 2)) (take 1 rows)
            else rows)

-- A random A and b for solving Ax = b.
-- Half the time b is A times a random x, so we know there is a solution.
genSystem :: Gen (Matrix, [Complex])
genSystem = do
  a       <- genMatrix
  x       <- vectorOf (numCols a) genEntry
  randomB <- vectorOf (length a) genEntry
  b       <- elements [randomB, concat (mulM a (transpose [x]))]
  return (a, b)

-- Showing a number and then reading it back gives the same number.
prop_showThenParse :: Complex -> Bool
prop_showThenParse z = parseComplex (showComplex z) == Just z

-- Doing rref to something already in RREF changes nothing.
prop_rrefTwice :: Matrix -> Bool
prop_rrefTwice m = fst (rref reduced) == reduced
  where
    reduced = fst (rref m)

-- A matrix and its transpose have the same rank.
prop_rankTranspose :: Matrix -> Bool
prop_rankTranspose m = rank m == rank (transpose m)

-- A matrix and its transpose have the same determinant.
prop_detTranspose :: Matrix -> Bool
prop_detTranspose m = determinant m == determinant (transpose m)

-- A matrix times its inverse is the identity.
prop_inverse :: Matrix -> Bool
prop_inverse m = case inverse m of
  Left _    -> True
  Right inv -> mulM m inv == identity (numCols m)

-- There's an inverse exactly when the determinant isn't 0.
prop_inverseExists :: Matrix -> Bool
prop_inverseExists m = case inverse m of
  Left _  -> determinant m == Right 0
  Right inv -> determinant m /= Right 0

-- A times any vector in the null space is zero.
prop_nullSpace :: Matrix -> Bool
prop_nullSpace m = all isZero [ mulM m (transpose [v]) | v <- nullSpace m ]
  where
    isZero = all (all (== 0))

-- Any vector in the left null space times A is zero.
prop_leftNullSpace :: Matrix -> Bool
prop_leftNullSpace m = all isZero [ mulM [v] m | v <- leftNullSpace m ]
  where
    isZero = all (all (== 0))

-- The vectors in each basis are independent.
prop_basesIndependent :: Matrix -> Bool
prop_basesIndependent m =
  all independent [columnSpace m, rowSpace m, nullSpace m, leftNullSpace m]
  where
    independent vs = rank vs == length vs

-- Any solution really does solve Ax = b, and there is no solution
-- exactly when adding b to the matrix makes the rank go up.
prop_solve :: (Matrix, [Complex]) -> Bool
prop_solve (a, b) = case solve a b of
  Left _               -> False
  Right NoSolution     -> rankWithB > rank a
  Right (Unique x)     -> works x && rankWithB == rank a
  Right (Infinite x _) -> works x && rankWithB == rank a
  where
    works x   = concat (mulM a (transpose [x])) == b
    rankWithB = rank (transpose (transpose a ++ [b]))

-- PA = LU, with L lower triangular and zeros below the diagonal of U.
prop_lu :: Matrix -> Bool
prop_lu m = mulM p m == mulM l u && isLowerTriangular l && zeroWhere (>) u
  where
    LU { luP = p, luL = l, luU = u } = lu m

-- The two parts have the right symmetry, and add up to the original.
prop_splitSymmetric :: Matrix -> Bool
prop_splitSymmetric m = case splitSymmetric m of
  Left _       -> False
  Right (s, k) -> isSymmetric s && isSkewSymmetric k
                    && zipWith (zipWith (+)) s k == m

main :: IO ()
main = do
  quickCheck (forAll genMatrix prop_rrefTwice)
  quickCheck (forAll genMatrix prop_rankTranspose)
  quickCheck (forAll genSquare prop_detTranspose)
  quickCheck (forAll genSquare prop_inverse)
  quickCheck (forAll genSquare prop_inverseExists)
  quickCheck (forAll genMatrix prop_nullSpace)
  quickCheck (forAll genMatrix prop_leftNullSpace)
  quickCheck (forAll genMatrix prop_basesIndependent)
  quickCheck (forAll genSystem prop_solve)
  quickCheck (forAll genMatrix prop_lu)
  quickCheck (forAll genSquare prop_splitSymmetric)
  quickCheck (forAll genEntry prop_showThenParse)
