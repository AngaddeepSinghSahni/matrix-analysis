module Complex where

import Data.Ratio (numerator, denominator)

-- Complex a b means a + bi, where a and b are exact fractions.
data Complex = Complex Rational Rational
  deriving Eq

-- Makes ghci print complex numbers the way we'd write them.
instance Show Complex where
  show = showComplex

i :: Complex
i = Complex 0 1

conjugate :: Complex -> Complex
conjugate (Complex a b) = Complex a (-b)

-- Teaches Haskell how +, * and - work on complex numbers.
instance Num Complex where
  Complex a b + Complex c d = Complex (a + c) (b + d)
  Complex a b * Complex c d = Complex ((a * c) - (b * d)) ((a * d) + (b * c))
  negate (Complex a b)      = Complex (-a) (-b)

  fromInteger n = Complex (fromInteger n) 0

  -- Haskell needs these two as well, but we never use them.
  abs z    = z
  signum _ = 1

sizeSquared :: Complex -> Rational
sizeSquared (Complex a b) = (a^2) + (b^2)

-- Teaches Haskell how to divide. It works out x / y as x * recip y.
instance Fractional Complex where
  -- recip z means 1 / z.
  recip z = Complex (a / n) (b / n)
    where
      Complex a b = conjugate z
      n           = sizeSquared z

  fromRational q = Complex q 0

-- A fraction as text, like 3 or 1/2.
showQ :: Rational -> String
showQ q
  | denominator q == 1 = show (numerator q)
  | otherwise          = show (numerator q) ++ "/" ++ show (denominator q)

showImaginary :: Rational -> String
showImaginary 1    = "i"
showImaginary (-1) = "-i"
showImaginary b    = showQ b ++ "i"

-- A complex number as text, like 3, 2i or 1/2-3i (no spaces).
showComplex :: Complex -> String
showComplex (Complex a b)
  | b == 0    = showQ a
  | a == 0    = showImaginary b
  | b > 0     = showQ a ++ "+" ++ showImaginary b
  | otherwise = showQ a ++ showImaginary b
