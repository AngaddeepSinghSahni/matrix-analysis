module Report where

import RowReduction
import MatrixOps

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
  , repInverse         :: Either String Matrix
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
    , repInverse         = inverse m
    }
  where
    (refMat, refSteps)  = ref m
    (rrefMat, allSteps) = rref m
    extraSteps          = drop (length refSteps) allSteps