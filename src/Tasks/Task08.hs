module Tasks.Task08 (run) where

import Text.Types
import Text.Utils (allWords, startsWithVowel)
import Data.List (sort)

-- 8.	Слова тексту, що починаються з голосних літер, розсортувати в алфавітному порядку за першою літерою слова.

run :: [Sentence] -> String
run sentences =
  let vowelWords =
        filter startsWithVowel (allWords sentences)
      sorted = sort vowelWords
  in unlines sorted