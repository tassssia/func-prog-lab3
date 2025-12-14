module Tasks.Task11 (run) where

import Text.Types
import Text.Parse (sentenceToString)

-- 11.	У кожному реченні тексту виключити підстроку максимальної довжини, що починається і закінчується заданими символами.

run :: [Sentence] -> [String] -> String
run sentences args =
  case args of
    (startStr:endStr:_) ->
      case (startStr, endStr) of
        (s:_, e:_) ->
          unlines (map (processSentence s e) sentences)
        _ -> "Task 11 error: start and end symbols must be characters."
    _ ->
      "Task 11 usage: lab3 11 <startChar> <endChar>"

processSentence :: Char -> Char -> Sentence -> String
processSentence start end s =
  let text = sentenceToString s
  in removeLongestSubstring start end text

removeLongestSubstring :: Char -> Char -> String -> String
removeLongestSubstring start end str =
  case longestSpan start end str of
    Nothing        -> str
    Just (i, j)    -> take i str ++ drop (j + 1) str

longestSpan :: Char -> Char -> String -> Maybe (Int, Int)
longestSpan start end str =
  let starts = [ i | (i,c) <- zip [0..] str, c == start ]
      ends   = [ j | (j,c) <- zip [0..] str, c == end ]
      spans  = [ (i,j) | i <- starts, j <- ends, i < j ]
  in case spans of
      [] -> Nothing
      _  -> Just (maximumByLength spans)

maximumByLength :: [(Int,Int)] -> (Int,Int)
maximumByLength = foldl1 pickLonger
 where
  pickLonger p@(i1,j1) q@(i2,j2)
    | (j2 - i2) > (j1 - i1) = q
    | otherwise            = p
