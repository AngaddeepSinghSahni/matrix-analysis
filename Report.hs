module Report where

import RowReduction
import MatrixOps

data Report = Report
  { repSize            :: (Int, Int)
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
    { repSize            = matrixSize m
    , repIsSquare        = isSquare m
    , repRank            = rank m
    , repNullity         = nullity m
    , repPivots          = pivotPositions m
    , repFreeColumns     = freeColumns m
    , repColsIndependent = columnsIndependent m
    , repRowsIndependent = rowsIndependent m
    , repDeterminant     = determinant m
    , repInverse         = inverse m
    , repRref            = reduced
    , repRrefSteps       = steps
    }
  where
    (reduced, steps) = rref m