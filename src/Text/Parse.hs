module Text.Parse
  ( toSentences
  , sentenceToString
  , normalizeWord
  , isQuestion
  ) where

import Text.Types
import Text.Normalize (normalizeSpaces)
import Data.Char (isAlphaNum, toLower)

toSentences :: String -> [Sentence]
toSentences raw =
  let t = normalizeSpaces raw
  in go [] [] t
 where
  go acc cur [] =
    let acc' = pushIfNotEmpty acc cur Nothing
    in reverse acc'
  go acc cur (c:cs)
    | c `elem` ".!?" =
        let acc' = pushIfNotEmpty acc cur (Just c)
        in go acc' [] cs
    | otherwise =
        go acc (cur ++ [c]) cs

  pushIfNotEmpty acc cur endMark =
    let ws = map WordT . filter (not . null) . map normalizeWord $ splitWords cur
    in if null ws then acc else Sentence ws endMark : acc

splitWords :: String -> [String]
splitWords = foldr step [""]
 where
  step ch (w:ws)
    | isWordChar ch = (ch:w):ws
    | otherwise     = "":(w:ws)
  step _ [] = [""]

isWordChar :: Char -> Bool
isWordChar ch = isAlphaNum ch || ch == '\'' || ch == '’' || ch == '-'

normalizeWord :: String -> String
normalizeWord = map toLower . filter isWordChar

sentenceToString :: Sentence -> String
sentenceToString (Sentence ws endMark) =
  unwords (map unWord ws) ++ maybe "" (:[]) endMark

isQuestion :: Sentence -> Bool
isQuestion (Sentence _ endMark) = endMark == Just '?'
