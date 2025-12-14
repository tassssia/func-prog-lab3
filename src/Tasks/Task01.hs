module Tasks.Task01 (run) where

import Text.Types
import qualified Data.Map.Strict as M
import qualified Data.Set as S

-- 1.	Знайти найбільшу кількість речень тексту, в яких є однакові слова.

run :: [Sentence] -> String
run sentences =
  let wordToSentenceCount = countSentences sentences
      maxCount =
        case M.elems wordToSentenceCount of
          [] -> 0
          xs -> maximum xs
      bestWords =
        [ w | (w,c) <- M.toList wordToSentenceCount, c == maxCount ]
  in unlines
      [ "Maximum number of sentences containing the same word:"
      , show maxCount
      , "Word(s):"
      , unwords bestWords
      ]

countSentences :: [Sentence] -> M.Map String Int
countSentences = foldl addSentence M.empty
 where
  addSentence acc (Sentence ws _) =
    let uniqueWords =
          S.fromList [ w | WordT w <- ws ]
    in S.foldl'
         (\m w -> M.insertWith (+) w 1 m)
         acc
         uniqueWords
