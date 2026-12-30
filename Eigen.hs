module Eigen where

import Data.List (nub)
import Data.Ratio ((%), numerator, denominator, approxRational)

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
divisors n = small ++ [ abs n `div` d | d <- reverse small, d * d /= abs n ]
  where
    -- Divisors come in pairs, like 3 x 4 = 12, so we only search up to the square root.
    small = [ d | d <- takeWhile (\d -> d * d <= abs n) [1 ..], n `mod` d == 0 ]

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
      (constant : _)
        | abs constant > 10 ^ 12 -> []   -- too many to try, so approxRoots does it
        | otherwise              -> 0 : map fromRational (candidates constant (last whole))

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

quadraticRoots :: Rational -> Rational -> Maybe [Complex]
quadraticRoots b c = case exactSqrt (b * b - 4 * c) of
  Nothing -> Nothing
  Just s  -> Just [ (Complex (-b) 0 + s) / 2, (Complex (-b) 0 - s) / 2 ]

-- Simplifies a square root: 200 gives (10, 2), meaning 10 root 2.
simplifyRoot :: Integer -> (Integer, Integer)
simplifyRoot n = (r, n `div` (r * r))
  where
    r = last [ d | d <- takeWhile (\d -> d * d <= n) [1 ..], n `mod` (d * d) == 0 ]

findRoots :: Poly -> ([Complex], Poly)
findRoots p = case rationalRoots p of
  []      -> ([], p)
  (r : _) -> (r : more, left)
    where
      (more, left) = findRoots (divideRoot r p)

-- An eigenvalue is an exact number, has a square root in it, or is only a decimal.
data Eigenvalue
  = Exact Complex
  | Surd Rational Rational Integer   -- Surd a b n means a + b * sqrt n
  | Approx Complex                   -- not exact, shown as a decimal
  deriving Eq

instance Show Eigenvalue where
  show = showEigenvalue

showEigenvalue :: Eigenvalue -> String
showEigenvalue (Exact z)    = showComplex z
showEigenvalue (Approx z)   = "~" ++ showDecimals z
showEigenvalue (Surd a b n) = start ++ plus ++ times ++ "sqrt(" ++ show (abs n) ++ ")" ++ end
  where
    start = if a == 0 then "" else showQ a
    plus  = if a /= 0 && b > 0 then "+" else ""
    times | b == 1    = ""
          | b == -1   = "-"
          | otherwise = showQ b ++ "*"
    end   = if n < 0 then "i" else ""

-- The roots of x^2 + bx + c when there's a square root left in them.
surdRoots :: Rational -> Rational -> [Eigenvalue]
surdRoots b c = [Surd (-b / 2) k n, Surd (-b / 2) (-k) n]
  where
    d           = b * b - 4 * c
    (r, inside) = simplifyRoot (abs (numerator d * denominator d))
    k           = fromIntegral r / (2 * fromIntegral (denominator d))
    n           = if d < 0 then -inside else inside

-- A complex number to 4 decimal places, like 1.2599 or -0.6300+1.0911i.
showDecimals :: Complex -> String
showDecimals (Complex a b)
  | tiny b    = decimal a
  | tiny a    = decimal b ++ "i"
  | b > 0     = decimal a ++ "+" ++ decimal b ++ "i"
  | otherwise = decimal a ++ decimal b ++ "i"
  where
    tiny q    = abs q < 1 / 20000
    decimal q = (if q < 0 then "-" else "") ++ show whole ++ "." ++ zeros ++ show part
      where
        (whole, part) = (round (abs q * 10000) :: Integer) `divMod` 10000
        zeros         = replicate (4 - length (show part)) '0'

-- Finds every root as a decimal: start with guesses, then improve them 100 times.
approxRoots :: Poly -> [Complex]
approxRoots p = iterate improveAll guesses !! 100
  where
    improveAll xs = [ shorten (improve x (others i xs)) | (i, x) <- zip [0 ..] xs ]
    others i xs   = [ y | (j, y) <- zip [0 ..] xs, j /= i ]

    -- Moves one guess x closer to a root. ys is all the other guesses.
    improve x ys
      | bottom == 0 = x
      | otherwise   = x - evalPoly p x / bottom
      where
        bottom = product [ x - y | y <- ys ]

    -- Starting guesses, spread out around a circle.
    guesses = [ shorten (fromRational size * Complex (2/5) (9/10) ^ k) | k <- [1 .. length p - 1] ]
    size    = toRational (2 * maximum (1 : [ magnitude c ** (1 / k) | (c, k) <- zip (drop 1 (reverse p)) [1 ..] ]))
    magnitude (Complex a b) = fromRational (abs a + abs b) :: Double

    -- Cuts a number to 60 decimal places, so the fractions don't get huge.
    shorten (Complex a b) = Complex (cut a) (cut b)
    cut q = round (q * 10 ^ 60) % (10 ^ 60)

-- If a decimal is really a simple fraction, use the exact version.
makeExact :: Poly -> Complex -> Eigenvalue
makeExact p z@(Complex a b)
  | evalPoly p simple == 0 = Exact simple
  | otherwise              = Approx z
  where
    simple = Complex (approxRational a (1 / 10 ^ 9)) (approxRational b (1 / 10 ^ 9))

-- Solves the polynomial left over from findRoots.
solveLeftover :: Poly -> [Eigenvalue]
solveLeftover [_]    = []
solveLeftover [c, _] = [Exact (-c)]
solveLeftover [Complex c 0, Complex b 0, _] = case quadraticRoots b c of
  Just roots -> map Exact roots
  Nothing    -> surdRoots b c
solveLeftover p      = map (makeExact p) (approxRoots p)

eigenvalues :: Matrix -> Either String [Eigenvalue]
eigenvalues m = do
  p <- charPoly m
  let (found, left) = findRoots p
  return (map Exact found ++ solveLeftover left)
