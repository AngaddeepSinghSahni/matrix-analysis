module Render where

import RowReduction
import Report

showMatrix :: Matrix -> String
showMatrix m = unlines (map (unwords . map pad) strs)
  where
    strs  = map (map showQ) m
    width = maximum (1 : map length (concat strs))
    pad s = replicate (width - length s) ' ' ++ s

yesNo :: Bool -> String
yesNo b = if b then "yes" else "no"

showColumns :: [Int] -> String
showColumns []   = "none"
showColumns cols = unwords (map show (map (+1) cols))

showResult :: (a -> String) -> Either String a -> String
showResult f (Right x)  = f x
showResult _ (Left err) = err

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
  , "Determinant: " ++ showResult showQ (repDeterminant r)
  , ""
  , "RREF:"
  , showMatrix (repRref r)
  , "Inverse:"
  , showResult showMatrix (repInverse r)
  ]
  where
    (rows, cols) = repSize r