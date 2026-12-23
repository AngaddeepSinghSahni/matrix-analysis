module Main (main) where

import Data.Ratio (numerator, denominator)
import RowReduction
import Input
import Report
import Render

printMatrix :: Matrix -> IO ()
printMatrix m = mapM_ (putStrLn . unwords . map pad) strs
  where
    strs  = map (map showQ) m
    width = maximum (1 : map length (concat strs))
    pad s = replicate (width - length s) ' ' ++ s

printSteps :: Matrix -> [Step] -> IO ()
printSteps original steps = do
  putStrLn "Start:"
  printMatrix original
  mapM_ showOne (zip steps (drop 1 matrices))
  where
    matrices = scanl (flip applyStep) original steps
    showOne (step, mat) = do
      putStrLn ""
      putStrLn (describeStep step)
      printMatrix mat

main :: IO ()
main = do
  m <- askMatrix
  case analyse m of
    Left err -> putStrLn err
    Right r  -> putStr (renderReport r)
