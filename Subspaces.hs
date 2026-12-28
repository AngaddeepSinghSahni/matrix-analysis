module Subspaces where

import Data.List (transpose)
import Complex
import RowReduction
import MatrixOps

-- A basis for the column space: the pivot columns of the ORIGINAL matrix.
columnSpace :: Matrix -> [[Complex]]
columnSpace m = [ columns !! c | c <- pivotColumns m ]
  where
    columns = transpose m

-- A basis for the row space: the rows of the RREF that aren't all zeros.
rowSpace :: Matrix -> [[Complex]]
rowSpace m = filter (any (/= 0)) reduced
  where
    (reduced, _) = rref m

-- A basis for the null space: one vector for each free column.
nullSpace :: Matrix -> [[Complex]]
nullSpace m = [ [ entry f c | c <- [0 .. numCols m - 1] ] | f <- freeColumns m ]
  where
    (reduced, _) = rref m
    pivots       = [ (c, r) | (r, c) <- pivotPositions m ]

    -- The number in position c of the vector for free column f.
    entry f c
      | c == f    = 1
      | otherwise = case lookup c pivots of
          Just r  -> -(reduced !! r !! f)
          Nothing -> 0

-- A basis for the left null space: the vectors x where xA = 0.
leftNullSpace :: Matrix -> [[Complex]]
leftNullSpace m = nullSpace (transpose m)
