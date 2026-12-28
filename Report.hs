module Report where

import RowReduction
import MatrixOps
import Subspaces
import Checks
import LU

data Report = Report
  { repMatrix          :: Matrix
  , repRef             :: Matrix
  , repRefSteps        :: [Step]
  , repSize            :: (Int, Int)
  , repIsSquare        :: Bool
  , repRank            :: Int
  , repNullity         :: Int
  , repPivots          :: [(Int, Int)]
  , repFreeColumns     :: [Int]
  , repColsIndependent :: Bool
  , repRowsIndependent :: Bool
  , repDeterminant     :: Either String Rational
  , repTrace           :: Either String Rational
  , repProperties      :: [(String, Bool)]
  , repColumnSpace     :: [[Rational]]
  , repRowSpace        :: [[Rational]]
  , repNullSpace       :: [[Rational]]
  , repLeftNullSpace   :: [[Rational]]
  , repInverse         :: Either String Matrix
  , repLU              :: LU
  , repSplit           :: Either String (Matrix, Matrix)   -- symmetric, skew-symmetric
  , repRref            :: Matrix
  , repRrefSteps       :: [Step]
  } deriving Show

analyse :: Matrix -> Either String Report
analyse m = do
  _ <- validate m
  return Report
    { repMatrix          = m
    , repRef             = refMat
    , repRefSteps        = refSteps
    , repRref            = rrefMat
    , repRrefSteps       = extraSteps
    , repSize            = matrixSize m
    , repIsSquare        = isSquare m
    , repRank            = rank m
    , repNullity         = nullity m
    , repPivots          = pivotPositions m
    , repFreeColumns     = freeColumns m
    , repColsIndependent = columnsIndependent m
    , repRowsIndependent = rowsIndependent m
    , repDeterminant     = determinant m
    , repLU              = lu m
    , repSplit           = splitSymmetric m
    , repTrace           = trace m
    , repProperties      = properties m
    , repColumnSpace     = columnSpace m
    , repRowSpace        = rowSpace m
    , repNullSpace       = nullSpace m
    , repLeftNullSpace   = leftNullSpace m
    , repInverse         = inverse m
    }
  where
    (refMat, refSteps)  = ref m
    (rrefMat, allSteps) = rref m
    extraSteps          = drop (length refSteps) allSteps

-- Every check, with its name and whether the matrix passes it.
properties :: Matrix -> [(String, Bool)]
properties m =
  [ ("diagonal",         isDiagonal m)
  , ("upper triangular", isUpperTriangular m)
  , ("lower triangular", isLowerTriangular m)
  , ("symmetric",        isSymmetric m)
  , ("skew-symmetric",   isSkewSymmetric m)
  , ("orthogonal",       isOrthogonal m)
  , ("normal",           isNormal m)
  , ("idempotent",       isIdempotent m)
  , ("nilpotent",        isNilpotent m)
  ]
