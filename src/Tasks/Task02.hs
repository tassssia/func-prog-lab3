module Tasks.Task02 (run) where

import Text.Types
import Text.Parse (sentenceToString)
import Data.List (sortOn)

-- 2.	Вивести всі пропозиції заданого тексту у порядку зростання кількості слів у кожному з них.

run :: [Sentence] -> String
run sentences =
  let sorted = sortOn (length . sWords) sentences
  in unlines (map sentenceToString sorted)
