module Solve where

import Complex
import RowReduction
import MatrixOps
import Subspaces

data Solution
  = NoSolution
  | Unique [Complex]                  -- the only solution
  | Infinite [Complex] [[Complex]]   -- one solution, and a basis for the null space
  deriving (Show, Eq)

-- Solves Ax = b.
solve :: Matrix -> [Complex] -> Either String Solution
solve a b
  | length a /= length b               = Left "b needs one number for each row of A"
  | n `elem` pivotColumns augmented    = Right NoSolution
  | null (nullSpace a)                 = Right (Unique (particular))
  | otherwise                          = Right (Infinite particular (nullSpace a))
  where
    n            = numCols a
    augmented    = zipWith (\row x -> row ++ [x]) a b 
    (reduced, _) = rref augmented
    pivots       = [ (c, r) | (r, c) <- pivotPositions augmented ]

    -- One solution: set every free variable to 0.
    particular = [ entry c | c <- [0 .. n - 1] ]
    entry c = case lookup c pivots of
      Just r  -> reduced !! r !! n
      Nothing -> 0
