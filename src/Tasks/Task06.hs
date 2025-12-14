module Tasks.Task06 (run) where

import Text.Types
import Text.Utils (allWords)
import Data.List (sort, groupBy)
import Data.Function (on)

-- 6.	Надрукувати слова тексту в алфавітному порядку за першою літерою. Слова, що починаються з нової літери, друкувати з червоного рядка.

run :: [Sentence] -> String
run sentences =
  let wordsSorted = sort (allWords sentences)
      grouped = groupBy sameFirstLetter wordsSorted
  in unlines (concatMap formatGroup grouped)

sameFirstLetter :: String -> String -> Bool
sameFirstLetter = (==) `on` firstChar

firstChar :: String -> Char
firstChar (c:_) = c
firstChar []    = '\0'

formatGroup :: [String] -> [String]
formatGroup [] = []
formatGroup ws@(w:_) =
  [ "" 
  , [firstChar w] ++ ":"
  , unwords ws
  ]
