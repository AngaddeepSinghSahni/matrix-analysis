module Parser where

import Data.Ratio ((%))
import Text.Read (readMaybe)

parseRational :: String -> Maybe Rational
parseRational str = case break (== '/') str of
  (whole, "")         -> case (readMaybe whole :: Maybe Integer) of
                            Nothing -> Nothing
                            Just n  -> Just (n % 1)
  (top, '/' : bottom) -> case (readMaybe top :: Maybe Integer, readMaybe bottom :: Maybe Integer) of
                            (Just n, Just d) -> if d == 0 then Nothing else Just (n % d)
                            _                -> Nothing
  _                   -> Nothing