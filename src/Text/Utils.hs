module Text.Utils
  ( allWords
  , vowelCount
  , vowelRatio
  , startsWithVowel
  , isConsonantStart
  , countChar
  , safeReadInt
  , splitByComma
  , rebuildSentenceFromWords
  ) where

import Text.Types
import Data.Char (toLower, isLetter)

allWords :: [Sentence] -> [String]
allWords ss =
  [ w
  | Sentence ws _ <- ss
  , WordT w <- ws
  , not (null w)
  ]

ukVowels :: [Char]
ukVowels = "aeiouy" ++ "аеєиіїоуюя"

isVowel :: Char -> Bool
isVowel c = toLower c `elem` ukVowels

vowelCount :: String -> Int
vowelCount = length . filter isVowel . filter isLetter

vowelRatio :: String -> Double
vowelRatio w =
  let letters = filter isLetter w
      total   = length letters
  in if total == 0
        then 0
        else fromIntegral (length (filter isVowel letters))
             / fromIntegral total

startsWithVowel :: String -> Bool
startsWithVowel (c:_) = isVowel c
startsWithVowel _     = False

isConsonantStart :: String -> Bool
isConsonantStart w@(c:_)
  | not (isLetter c) = False
  | otherwise        = not (startsWithVowel w)
isConsonantStart _ = False

countChar :: Char -> String -> Int
countChar ch = length . filter (\c -> toLower c == toLower ch)

safeReadInt :: String -> Maybe Int
safeReadInt s =
  case reads s of
    [(x,"")] -> Just x
    _        -> Nothing

splitByComma :: String -> [String]
splitByComma [] = []
splitByComma s  = go s
 where
  go str =
    let (a,b) = break (== ',') str
    in case b of
        []     -> [trim a]
        (_:xs) -> trim a : go xs

  trim = dropWhile (== ' ') . reverse . dropWhile (== ' ') . reverse

rebuildSentenceFromWords :: Sentence -> [String] -> String
rebuildSentenceFromWords (Sentence _ endMark) newWs =
  unwords newWs ++ maybe "" (:[]) endMark
