module Eigen where

import Data.List (nub)
import Data.Ratio ((%), numerator, denominator)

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

    addToDiagonal c m = zipWith (zipWith (+)) m (map (map (* c)) (identity n))

-- Every positive whole number that divides n.
divisors :: Integer -> [Integer]
divisors n = [ d | d <- [1 .. abs n], n `mod` d == 0 ]

-- Every fraction that could be a root, given the constant and leading coefficients.
candidates :: Integer -> Integer -> [Rational]
candidates constant leading =
  nub [ sign * (p % q) | p <- divisors constant, q <- divisors leading, sign <- [1, -1] ]

-- Multiplies through to get rid of fractions: [1/2, -3/2, 1] becomes [1, -3, 2].
clearFractions :: [Rational] -> [Integer]
clearFractions qs = [ numerator (q * fromIntegral common) | q <- qs ]
  where
    common = foldr lcm 1 (map denominator qs)

rationalRoots :: Poly -> [Complex]
rationalRoots p
  | any (\(Complex _ b) -> b /= 0) p = []   -- only works for real coefficients
  | otherwise                        = [ x | x <- possible, evalPoly p x == 0 ]
  where
    whole    = clearFractions [ a | Complex a _ <- p ]
    possible = case dropWhile (== 0) whole of
      []             -> []
      (constant : _) -> 0 : map fromRational (candidates constant (last whole))

divideRoot :: Complex -> Poly -> Poly
divideRoot r p = reverse (init (scanl1 step (reverse p)))
  where
    step total c = c + (r * total)

sqrtWhole :: Integer -> Maybe Integer
sqrtWhole n = case [ r | r <- takeWhile (\r -> r * r <= n) [0 ..], r * r == n ] of
  (r : _) -> Just r
  []      -> Nothing

sqrtFraction :: Rational -> Maybe Rational
sqrtFraction q = case (sqrtWhole (numerator q), sqrtWhole (denominator q)) of
  (Just a, Just b) -> Just (a % b)
  _                -> Nothing

exactSqrt :: Rational -> Maybe Complex
exactSqrt q
  | q >= 0 = case sqrtFraction q of
      Just s  -> Just (Complex s 0)
      Nothing -> Nothing
  | otherwise = case sqrtFraction (-q) of
      Just s  -> Just (Complex 0 s)
      Nothing -> Nothing

-- The two roots of x^2 + bx + c, if they're exact.
quadraticRoots :: Rational -> Rational -> Maybe [Complex]
quadraticRoots b c = case exactSqrt (b * b - 4 * c) of
  Nothing -> Nothing
  Just s  -> Just [ (Complex (-b) 0 + s) / 2, (Complex (-b) 0 - s) / 2 ]

-- Simplifies a square root: 200 gives (10, 2), meaning 10 root 2.
simplifyRoot :: Integer -> (Integer, Integer)
simplifyRoot n = (r, n `div` (r * r))
  where
    r = last [ d | d <- takeWhile (\d -> d * d <= n) [1 ..], n `mod` (d * d) == 0 ]