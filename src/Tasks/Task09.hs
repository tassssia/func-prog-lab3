module Tasks.Task09 (run) where

import Text.Types
import Text.Utils (allWords, countChar)
import Data.List (sortOn)

-- 9.	Всі слова тексту розсортувати за зростанням кількості заданої літери в слові. Слова з однаковою кількістю розташувати за абеткою.

run :: [Sentence] -> [String] -> String
run sentences args =
  case args of
    (charStr:_) ->
      case charStr of
        (ch:_) ->
          let wordsList = allWords sentences
              key w = (countChar ch w, w)
              sorted = sortOn key wordsList
          in unlines sorted
        _ -> "Task 9 error: empty character argument."
    _ ->
      "Task 9 usage: lab3 9 <letter>"
