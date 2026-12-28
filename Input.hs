module Input where

import Complex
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

-- Asks for a list of numbers, and asks again until there are the right amount.
askNumbers :: String -> Int -> IO [Complex]
askNumbers question count = do
  putStrLn question
  line <- getLine
  case parseRowOf count line of
    Right row -> return row
    Left err  -> do
      putStrLn err
      askNumbers question count

askRow :: Int -> Int -> IO [Complex]
askRow cols i = askNumbers ("Row " ++ show i ++ ":") cols

askMatrix :: IO Matrix
askMatrix = do
  rows <- askSize "How many rows?"
  cols <- askSize "How many columns?"
  mapM (askRow cols) [1 .. rows]

askYesNo :: String -> IO Bool
askYesNo question = do
  putStrLn question
  line <- getLine
  case line of
    "y" -> return True
    "n" -> return False
    _   -> do
      putStrLn "Please type y or n."
      askYesNo question
