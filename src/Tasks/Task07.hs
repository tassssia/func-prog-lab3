module Tasks.Task07 (run) where

import Text.Types
import Text.Utils (allWords, vowelRatio)
import Data.List (sortOn)

-- 7.	Розсортувати слова тексту щодо зростання частки голосних букв (відношення кількості голосних до загальної кількості букв у слові).

run :: [Sentence] -> String
run sentences =
  let wordsList = allWords sentences
      sorted = sortOn vowelRatio wordsList
  in unlines sorted
