module Main (main) where

import Input
import Report
import Render
import RowReduction
import Solve

main :: IO ()
main = do
  m <- askMatrix
  case analyse m of
    Left err -> putStrLn err
    Right r  -> do
      putStr (renderReport r)
      yes <- askYesNo "Solve Ax = b with this matrix? (y/n)"
      if yes then solveFor m else return ()

-- Asks for b, then prints the solution to Ax = b.
solveFor :: Matrix -> IO ()
solveFor a = do
  b <- askNumbers "Enter b, with spaces between the numbers:" (length a)
  case solve a b of
    Left err       -> putStrLn err
    Right solution -> putStrLn (showSolution solution)
