module Main (main) where

import Complex
import RowReduction
import MatrixOps
import Parser
import Checks

-- Prints PASS or FAIL, then the test's name.
check :: String -> Bool -> IO ()
check name ok = putStrLn ((if ok then "PASS " else "FAIL ") ++ name)

main :: IO ()
main = do
  putStrLn "--- Known answers ---"
  check "rank"              (rank [[1,2],[2,4]] == 1)
  check "nullity"           (nullity [[1,2],[2,4]] == 1)
  check "free columns"      (freeColumns [[1,2,3],[2,4,6]] == [1,2])
  check "determinant"       (determinant [[1,2],[3,4]] == Right (-2))
  check "inverse"           (inverse [[1,2],[3,4]] == Right [[-2,1],[3/2,-1/2]])
  check "det with a swap"   (determinant [[0,1],[1,0]] == Right (-1))
  check "3x3 determinant"   (determinant [[2,0,1],[1,3,2],[1,1,4]] == Right 18)
  check "rref"              (fst (rref [[1,2],[3,4]]) == identity 2)
  check "rref of zeros"     (rref [[0,0],[0,0]] == ([[0,0],[0,0]], []))
  check "pivots skip a col" (pivotColumns [[0,1,2],[0,0,3]] == [1,2])
  check "dependent columns" (not (columnsIndependent [[1,2],[2,4]]))
  check "independent rows"  (rowsIndependent [[1,0,2],[0,1,3]])
  check "singular inverse"  (inverse [[1,2],[2,4]] == Left "No inverse - The matrix is singular (determinant is 0)")

  putStrLn "--- Goofy inputs ---"
  check "word"              (parseRational "cat" == Nothing)
  check "nothing typed"     (parseRational "" == Nothing)
  check "divide by zero"    (parseRational "1/0" == Nothing)
  check "double slash"      (parseRational "1//2" == Nothing)
  check "two slashes"       (parseRational "1/2/3" == Nothing)
  check "just a slash"      (parseRational "/" == Nothing)
  check "minus on bottom"   (parseRational "1/-2" == Just (-1/2))
  check "size of zero"      (parseSize "0" == Nothing)
  check "decimal size"      (parseSize "2.5" == Nothing)
  check "one bad number"    (parseRow "1 cat 3" == Nothing)
  check "extra spaces"      (parseRow "  1   2 " == Just [1,2])
  check "empty row"         (parseRowOf 3 "" == Left "Expected 3 numbers but got 0")
  check "uneven rows"       (validate [[1,2],[3]] == Left "All rows must have the same number of entries.")
  check "det not square"    (determinant [[1,2,3],[4,5,6]] == Left "Matrix is not square")
  check "quote marks"       (parseRow "\"1 2\"" == Nothing)
  check "commas"            (parseRow "1,2" == Nothing)
  check "decimal"           (parseRational "0.5" == Nothing)
  check "negative size"     (parseSize "-2" == Nothing)
  check "empty matrix"      (validate [] == Left "All rows must have the same number of entries.")
  check "brackets"          (parseRational "(3)" == Nothing)
  check "hex number"        (parseRational "0x10" == Nothing)

  putStrLn "--- Checks ---"
  let plain = [[1,2],[3,4]]   -- should fail every check
  check "diagonal"          (isDiagonal [[1,0],[0,2]] && not (isDiagonal plain))
  check "upper triangular"  (isUpperTriangular [[1,2],[0,3]] && not (isUpperTriangular plain))
  check "lower triangular"  (isLowerTriangular [[1,0],[2,3]] && not (isLowerTriangular plain))
  check "upper isn't lower" (not (isLowerTriangular [[1,2],[0,3]]))
  check "symmetric"         (isSymmetric [[1,2],[2,3]] && not (isSymmetric plain))
  check "skew-symmetric"    (isSkewSymmetric [[0,2],[-2,0]] && not (isSkewSymmetric plain))
  check "orthogonal"        (isOrthogonal [[3/5,4/5],[-4/5,3/5]] && not (isOrthogonal plain))
  check "normal"            (isNormal [[1,2],[-2,1]] && not (isNormal plain))
  check "idempotent"        (isIdempotent [[1,0],[0,0]] && not (isIdempotent plain))
  check "nilpotent"         (isNilpotent [[0,1],[0,0]] && not (isNilpotent plain))
  check "not square"        (not (isIdempotent [[1,0]]))

  putStrLn "--- Complex numbers ---"
  check "i squared"         (i * i == -1)
  check "multiply"          (Complex 1 2 * Complex 3 4 == Complex (-5) 10)
  check "divide"            (Complex 1 2 / Complex 3 4 == Complex (11/25) (2/25))
  check "conjugate"         (conjugate (Complex 1 2) == Complex 1 (-2))
  check "complex det"       (determinant [[i,1],[1,i]] == Right (-2))
  check "complex inverse"   (inverse [[i,0],[0,2]] == Right [[-i,0],[0,1/2]])
  check "show real"         (showComplex (Complex (1/2) 0) == "1/2")
  check "show complex"      (map showComplex [Complex 0 2, Complex (1/2) 3, Complex (1/2) (-3)] == ["2i","1/2+3i","1/2-3i"])
  check "Hermitian"         (isHermitian [[2,i],[-i,3]] && not (isHermitian [[2,i],[i,3]]))
  check "skew-Hermitian"    (isSkewHermitian [[i,2],[-2,0]] && not (isSkewHermitian [[1,2],[-2,0]]))
  check "unitary"           (isUnitary [[0,i],[i,0]] && not (isUnitary [[1,i],[i,1]]))

  putStrLn "--- Typing complex numbers ---"
  check "real"              (parseComplex "-1/2" == Just (-1/2))
  check "just i"            (parseComplex "i" == Just i)
  check "minus i"           (parseComplex "-i" == Just (-i))
  check "imaginary"         (parseComplex "-3i" == Just (Complex 0 (-3)))
  check "both parts"        (parseComplex "1/2-3i" == Just (Complex (1/2) (-3)))
  check "two plus i"        (parseComplex "2+i" == Just (Complex 2 1))
  check "two minus i"       (parseComplex "-2-i" == Just (Complex (-2) (-1)))
  check "i twice"           (parseComplex "2ii" == Nothing)
  check "i in the middle"   (parseComplex "2i3" == Nothing)
  check "missing number"    (parseComplex "+i+" == Nothing)
  check "zero on bottom"    (parseComplex "1+1/0i" == Nothing)
  check "row of complex"    (parseRow "1 2i 3-i" == Just [1, Complex 0 2, Complex 3 (-1)])
