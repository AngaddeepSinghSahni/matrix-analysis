module Render where

import Complex
import RowReduction
import Report
import MatrixOps
import LU
import Solve
import Data.List (intercalate)

showMatrix :: Matrix -> String
showMatrix m = unlines (map (unwords . map pad) strs)
  where
    strs  = map (map showComplex) m
    width = maximum (1 : map length (concat strs))
    pad s = replicate (width - length s) ' ' ++ s

showSteps :: Matrix -> [Step] -> String
showSteps _ []           = "No steps needed.\n"
showSteps original steps = concat (map showOne (zip steps (drop 1 matrices)))
  where
    matrices = scanl (flip applyStep) original steps
    showOne (step, mat) = describeStep step ++ "\n" ++ showMatrix mat ++ "\n"

yesNo :: Bool -> String
yesNo b = if b then "yes" else "no"

showColumns :: [Int] -> String
showColumns []   = "none"
showColumns cols = unwords (map show (map (+1) cols))

showResult :: (a -> String) -> Either String a -> String
showResult f (Right x)  = f x
showResult _ (Left err) = err

-- A vector, like (1, -2, 1/2).
showVector :: [Complex] -> String
showVector v = "(" ++ intercalate ", " (map showComplex v) ++ ")"

showBasis :: [[Complex]] -> String
showBasis [] = "none (only the zero vector)"
showBasis vs = intercalate ", " (map showVector vs)

showSolution :: Solution -> String
showSolution NoSolution         = "No solution."
showSolution (Unique x)         = "One solution: x = " ++ showVector x
showSolution (Infinite x basis) =
  "Infinitely many solutions: x = " ++ showVector x ++ concat (zipWith term [1 ..] basis)
  where
    -- Turns the first vector into " + t1(-1, 1)", the second into " + t2(...)".
    term :: Int -> [Complex] -> String
    term i v = " + t" ++ show i ++ showVector v

-- The names of the checks that passed.
showProperties :: [(String, Bool)] -> String
showProperties ps = case [ name | (name, True) <- ps ] of
  []    -> "none"
  names -> intercalate ", " names

showInverseSteps :: Report -> String
showInverseSteps r = case repInverse r of
  Left _  -> "None, because there's no inverse.\n"
  Right _ -> showSteps (augment (repMatrix r)) (repRefSteps r ++ repRrefSteps r)

renderReport :: Report -> String
renderReport r = unlines
  [ "Size: " ++ show rows ++ " x " ++ show cols
  , "Square: " ++ yesNo (repIsSquare r)
  , "Rank: " ++ show (repRank r)
  , "Nullity: " ++ show (repNullity r)
  , "Pivot columns: " ++ showColumns (map snd (repPivots r))
  , "Free columns: " ++ showColumns (repFreeColumns r)
  , "Columns independent: " ++ yesNo (repColsIndependent r)
  , "Rows independent: " ++ yesNo (repRowsIndependent r)
  , "Determinant: " ++ showResult showComplex (repDeterminant r)
  , "Trace: " ++ showResult showComplex (repTrace r)
  , "Properties: " ++ showProperties (repProperties r)
  , ""
  , "Column space basis: " ++ showBasis (repColumnSpace r)
  , "Row space basis: " ++ showBasis (repRowSpace r)
  , "Null space basis: " ++ showBasis (repNullSpace r)
  , "Left null space basis: " ++ showBasis (repLeftNullSpace r)
  , ""
  , "REF steps:"
  , showSteps (repMatrix r) (repRefSteps r)
  , "REF:"
  , showMatrix (repRef r)
  , "RREF steps (carrying on from the REF):"
  , showSteps (repRef r) (repRrefSteps r)
  , "RREF:"
  , showMatrix (repRref r)
  , "Inverse steps (starting from [A | I]):"
  , showInverseSteps r
  , "Inverse:"
  , showResult showMatrix (repInverse r)
  , ""
  , "LU decomposition (PA = LU)"
  , "P:"
  , showMatrix (luP (repLU r))
  , "L:"
  , showMatrix (luL (repLU r))
  , "U:"
  , showMatrix (luU (repLU r))
  , "Symmetric part:"
  , showResult (showMatrix . fst) (repSplit r)
  , "Skew-symmetric part:"
  , showResult (showMatrix . snd) (repSplit r)
  ]
  where
    (rows, cols) = repSize r
