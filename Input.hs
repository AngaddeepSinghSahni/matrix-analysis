module Input where

import RowReduction
import Parser

askSize :: String -> IO Int
askSize question = do
  putStrLn question
  line <- getLine
  case parseSize line of
    Just n  -> return n
    Nothing -> do
      putStrLn "Please enter a whole number above 0."
      askSize question

askRow :: Int -> Int -> IO [Rational]
askRow cols i = do
  putStrLn ("Row " ++ show i ++ ":")
  line <- getLine
  case parseRowOf cols line of
    Right row -> return row
    Left err  -> do
      putStrLn err
      askRow cols i

askMatrix :: IO Matrix
askMatrix = do
  rows <- askSize "How many rows?"
  cols <- askSize "How many columns?"
  mapM (askRow cols) [1 .. rows]