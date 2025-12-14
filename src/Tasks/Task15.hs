module Tasks.Task15 (run) where

import Text.Types
import Text.Utils (rebuildSentenceFromWords)
import Data.Char (toLower)

-- 15.	Перетворити кожне слово у тексті, видаливши з нього наступні входження першої літери цього слова.

run :: [Sentence] -> String
run sentences =
  unlines (map processSentence sentences)

processSentence :: Sentence -> String
processSentence s@(Sentence ws _) =
  let wordsList = [ w | WordT w <- ws ]
      processed = map removeNextFirstLetter wordsList
  in rebuildSentenceFromWords s processed

removeNextFirstLetter :: String -> String
removeNextFirstLetter [] = []
removeNextFirstLetter (c:cs) =
  let first = toLower c
  in c : filter (\x -> toLower x /= first) cs
