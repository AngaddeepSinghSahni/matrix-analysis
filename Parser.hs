module Parser where

import Data.Ratio ((%))
import Text.Read (readMaybe)

parseRational :: String -> Maybe Rational
parseRational str
  | not (all (`elem` "0123456789-/") str) = Nothing
  | otherwise = case break (== '/') str of
      (whole, "")         -> case (readMaybe whole :: Maybe Integer) of
                                Nothing -> Nothing
                                Just n  -> Just (n % 1)
      (top, '/' : bottom) -> case (readMaybe top :: Maybe Integer, readMaybe bottom :: Maybe Integer) of
                                (Just n, Just d) -> if d == 0 then Nothing else Just (n % d)
                                _                -> Nothing
      _                   -> Nothing

parseRow :: String -> Maybe [Rational]
parseRow str = sequence (map parseRational (words str))

parseSize :: String -> Maybe Int
parseSize s = case (readMaybe s :: Maybe Int) of
                Just s | s > 0 -> Just s
                _              -> Nothing

parseRowOf :: Int -> String -> Either String [Rational]
parseRowOf s str = case parseRow str of
                    Nothing  -> Left "Use whole numbers or fractions, separated by spaces, e.g. 1 1/2 -3"
                    Just row
                     | length row == s -> Right row
                     | otherwise       -> Left ("Expected " ++ show s ++ " numbers but got " ++ show (length row))
