module Tasks.Task13 (run) where

import Text.Types
import Text.Utils (allWords, countChar)
import Data.List (sortOn)
import Data.Ord (Down(..))

-- 13.	Відсортувати слова у тексті за зменшенням кількості входжень заданого символу, а у разі рівності – за абеткою.

run :: [Sentence] -> [String] -> String
run sentences args =
  case args of
    (charStr:_) ->
      case charStr of
        (ch:_) ->
          let wordsList = allWords sentences
              key w = (Down (countChar ch w), w)
              sorted = sortOn key wordsList
          in unlines sorted
        _ ->
          "Task 13 error: empty character argument."
    _ ->
      "Task 13 usage: lab3 13 <letter>"

