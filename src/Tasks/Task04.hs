module Tasks.Task04 (run) where

import Text.Types
import Text.Parse (isQuestion)
import Text.Utils (safeReadInt)
import qualified Data.Set as S

-- 4.	У всіх запитаннях тексту знайти та надрукувати без повторень слова заданої довжини.

run :: [Sentence] -> [String] -> String
run sentences args =
  case args of
    (lenStr:_) ->
      case safeReadInt lenStr of
        Nothing ->
          "Task 4 error: word length must be an integer."
        Just len ->
          let wordsFromQuestions =
                [ w
                | s <- sentences
                , isQuestion s
                , WordT w <- sWords s
                , length w == len
                ]

              uniqueWords = S.toList (S.fromList wordsFromQuestions)
          in if null uniqueWords
                then "No words of given length found in questions."
                else unlines uniqueWords
    _ ->
      "Task 4 usage: <task> <file> <wordLength>"
