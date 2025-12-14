module Text.Normalize (normalizeSpaces) where

import Data.Char (isSpace)

normalizeSpaces :: String -> String
normalizeSpaces = unwords . words
