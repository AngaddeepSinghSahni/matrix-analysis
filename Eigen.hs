module Eigen where

import Complex
import RowReduction
import MatrixOps

-- [3, -4, 1] means 3 - 4x + x^2.
type Poly = [Complex]

-- Works out the polynomial at a number.
evalPoly :: Poly -> Complex -> Complex
evalPoly p x = sum [ c * (x^k) | (k, c) <- zip [0 ..] p ]

-- The coefficients of the characteristic polynomial (Faddeev-LeVerrier method).
charPoly :: Matrix -> Either String Poly
charPoly a
  | isSquare a = Right (go 1 a [1])
  | otherwise  = Left "Matrix is not square"
  where
    n = length a

    -- k counts up to n, m is the matrix so far, and coeffs is the answer so far.
    go :: Int -> Matrix -> Poly -> Poly
    go k m coeffs
      | k > n     = coeffs
      | otherwise = go (k + 1) next (c : coeffs)
      where
        c    = -(sum (diagonal m)) / fromIntegral k
        next = mulM a (addToDiagonal c m)

    -- Adds c to every number on the diagonal, which is m + cI.
    addToDiagonal c m = zipWith (zipWith (+)) m (map (map (* c)) (identity n))
