module Main (main) where

import Input
import Report
import Render

main :: IO ()
main = do
  m <- askMatrix
  case analyse m of
    Left err -> putStrLn err
    Right r  -> putStr (renderReport r)
