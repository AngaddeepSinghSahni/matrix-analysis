module Parser where

import Data.Ratio ((%))
import Text.Read (readMaybe)
import Complex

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

splitParts :: String -> (String, String)
splitParts str = case break (`elem` "+-") (drop 1 str) of
  (_, "")        -> ("", str)
  (before, rest) -> (take 1 str ++ before, rest)

-- The number in front of the i.
parseImaginary :: String -> Maybe Rational
parseImaginary ""           = Just 1
parseImaginary "+"          = Just 1
parseImaginary "-"          = Just (-1)
parseImaginary ('+' : rest) = parseRational rest
parseImaginary str          = parseRational str

parseComplex :: String -> Maybe Complex
parseComplex str
  | take 1 (reverse str) /= "i" = case parseRational str of
      Just a  -> Just (Complex a 0)
      Nothing -> Nothing
  | otherwise = case splitParts (init str) of
      ("", imag)   -> case parseImaginary imag of
        Just b  -> Just (Complex 0 b)
        Nothing -> Nothing
      (real, imag) -> case (parseRational real, parseImaginary imag) of
        (Just a, Just b) -> Just (Complex a b)
        _                -> Nothing

parseRow :: String -> Maybe [Complex]
parseRow str = sequence (map parseComplex (words str))

parseSize :: String -> Maybe Int
parseSize s = case (readMaybe s :: Maybe Int) of
                Just s | s > 0 -> Just s
                _              -> Nothing

parseRowOf :: Int -> String -> Either String [Complex]
parseRowOf s str = case parseRow str of
                    Nothing  -> Left "Use whole numbers or fractions, separated by spaces, e.g. 1 -1/2 2+3i"
                    Just row
                     | length row == s -> Right row
                     | otherwise       -> Left ("Expected " ++ show s ++ " numbers but got " ++ show (length row))
