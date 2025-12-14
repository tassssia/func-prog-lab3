module Tasks.Task14 (run) where

import Text.Types
import Text.Parse (sentenceToString)
import Data.Char (isAlphaNum, toLower)
import Data.List (maximumBy)
import Data.Ord (comparing)

-- 14.	У заданому тексті знайти підрядок максимальної довжини, є паліндромом, тобто. читається ліворуч праворуч і праворуч ліворуч однаково.

run :: [Sentence] -> String
run sentences =
  let text = concatMap sentenceToString sentences
      cleaned = normalize text
      pals = palindromes cleaned
  in case pals of
      [] -> "No palindromic substring found."
      _  -> "Longest palindrome:\n" ++ maximumBy (comparing length) pals

normalize :: String -> String
normalize = map toLower . filter isAlphaNum

palindromes :: String -> [String]
palindromes s =
  [ sub
  | i <- [0 .. length s - 1]
  , j <- [i + 1 .. length s]
  , let sub = take (j - i) (drop i s)
  , length sub > 1
  , isPalindrome sub
  ]

isPalindrome :: String -> Bool
isPalindrome str = str == reverse str
