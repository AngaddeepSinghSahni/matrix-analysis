module Input where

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