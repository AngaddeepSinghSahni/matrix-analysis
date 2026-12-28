module Checks where

import Data.List (transpose)
import RowReduction
import MatrixOps

-- Is every entry 0 in the positions where the test is True?
zeroWhere :: (Int -> Int -> Bool) -> Matrix -> Bool
zeroWhere test m =
  and [ x == 0 | (i, row) <- zip [0..] m, (j, x) <- zip [0..] row, test i j ]

-- i is the row and j is the column.
isDiagonal :: Matrix -> Bool
isDiagonal m = isSquare m && zeroWhere (\i j -> i /= j) m

isUpperTriangular :: Matrix -> Bool
isUpperTriangular m = isSquare m && zeroWhere (\i j -> i > j) m

isLowerTriangular :: Matrix -> Bool
isLowerTriangular m = isSquare m && zeroWhere (\i j -> i < j) m

-- A equals its transpose.
isSymmetric :: Matrix -> Bool
isSymmetric m = isSquare m && transpose m == m

-- The transpose of A equals -A.
isSkewSymmetric :: Matrix -> Bool
isSkewSymmetric m = isSquare m && transpose m == map (map negate) m

-- A times its transpose is the identity.
isOrthogonal :: Matrix -> Bool
isOrthogonal m = isSquare m && mulM (transpose m) m == identity (numCols m)

-- A squared equals A.
isIdempotent :: Matrix -> Bool
isIdempotent m = isSquare m && mulM m m == m

-- Some power of A is all zeros. For an n x n matrix, checking A^n is enough.
isNilpotent :: Matrix -> Bool
isNilpotent m = case powerM (length m) m of
  Left _  -> False
  Right p -> all (all (== 0)) p

-- A commutes with its transpose.
isNormal :: Matrix -> Bool
isNormal m = isSquare m && mulM m (transpose m) == mulM (transpose m) m