module MatrixOps where
import Data.List (transpose)
import Complex
import RowReduction

validate :: Matrix -> Either String Matrix
validate m
  | isRectangular m = Right m
  | otherwise       = Left "All rows must have the same number of entries."

matrixSize :: Matrix -> (Int,Int)
matrixSize mat = (numRows, numCols)
  where
    numRows = length mat
    numCols = case mat of
      (firstRow : _) -> length firstRow
      [] -> 0

isRectangular :: Matrix -> Bool
isRectangular [] = False
isRectangular (firstRow : rest) =
  not (null firstRow) && all (== length firstRow) (map length rest)

isSquare :: Matrix -> Bool
isSquare matrix = isRectangular matrix && length matrix == numCols matrix

stepFactor :: Step -> Complex
stepFactor (Swap _ _)        = -1
stepFactor (Scale k _)       = k
stepFactor (AddScaled _ _ _) = 1

totalFactor :: [Step] -> Complex
totalFactor []       = 1
totalFactor (s : ss) = stepFactor s * totalFactor ss

diagonal :: Matrix -> [Complex]
diagonal matrix = [ (matrix !! i) !! i | (i, row) <- zip [0..] matrix ]

determinant :: Matrix -> Either String Complex
determinant matrix
  | isSquare matrix = Right ((product (diagonal reduced)) / totalFactor steps)
  | otherwise       = Left "Matrix is not square"
  where
    (reduced, steps) = ref matrix

identity :: Int -> Matrix
identity n
  | n <= 0 = []
  | otherwise = [[ if r == c then 1 else 0 | c <- [0 .. n - 1] ] | r <- [0 .. n - 1]]

augment :: Matrix -> Matrix
augment matrix = zipWith (++) matrix (identity (length matrix))

inverse :: Matrix -> Either String Matrix
inverse matrix
  | not (isSquare matrix)  = Left "Matrix is not square"
  | leftHalf == identity n = Right rightHalf
  | otherwise              = Left "No inverse - The matrix is singular (determinant is 0)"
  where
    n = length matrix
    (reduced, _) = rref (augment matrix)
    leftHalf  = map (take n) reduced
    rightHalf = map (drop n) reduced

pivotPositions :: Matrix -> [(Int, Int)]
pivotPositions matrix = [ (r, c) | (r, row) <- zip [0..] rrefMatrix, Just c <- [findLeadingCol row 0] ]
  where
    (rrefMatrix, _) = rref matrix

pivotColumns :: Matrix -> [Int]
pivotColumns matrix = map snd (pivotPositions matrix)

rank :: Matrix -> Int
rank matrix = length (pivotColumns matrix)

nullity :: Matrix -> Int
nullity matrix = numCols matrix - rank matrix

columnsIndependent :: Matrix -> Bool
columnsIndependent matrix = numCols matrix == rank matrix

rowsIndependent :: Matrix -> Bool
rowsIndependent matrix = numRows == rank matrix
  where
    numRows = length matrix

freeColumns :: Matrix -> [Int]
freeColumns matrix = [c | c <- [0 .. numCols matrix - 1], c `notElem` pivotColumns matrix]

mulM :: Matrix -> Matrix -> Matrix
mulM a b = [ [ sum (zipWith (*) row col) | col <- transpose b ] | row <- a ]

trace :: Matrix -> Either String Complex
trace m
  | isSquare m = Right (sum (diagonal m))
  | otherwise  = Left "Matrix is not square"

powerM :: Int -> Matrix -> Either String Matrix
powerM n m
  | not (isSquare m) = Left "Matrix is not square"
  | n < 0            = Left "The power can't be negative"
  | otherwise        = Right (go n)
  where
    go 0 = identity (numCols m)
    go k = mulM m (go (k-1))

-- Splits a square matrix into its symmetric and skew-symmetric parts.
splitSymmetric :: Matrix -> Either String (Matrix, Matrix)
splitSymmetric m
  | isSquare m = Right (combine (\x y -> (x + y)/2), combine (\x y -> (x - y)/2))
  | otherwise  = Left "Matrix is not square"
  where
    combine f = zipWith (zipWith f) m (transpose m)

-- The adjoint: transpose the matrix, then conjugate every entry.
adjoint :: Matrix -> Matrix
adjoint m = map (map conjugate) (transpose m)
