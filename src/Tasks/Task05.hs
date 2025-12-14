module Tasks.Task05 (run) where

import Text.Types
import Text.Utils (rebuildSentenceFromWords)

-- 5.	У кожному реченні тексту поміняти місцями перше слово з останнім, не змінюючи довжини речення.

run :: [Sentence] -> String
run sentences =
  unlines (map swapSentence sentences)

swapSentence :: Sentence -> String
swapSentence s@(Sentence ws _) =
  let wordsList = [ w | WordT w <- ws ]
  in case wordsList of
      []  -> rebuildSentenceFromWords s []
      [x] -> rebuildSentenceFromWords s [x]
      _   ->
        let first = head wordsList
            lastW = last wordsList
            middle = tail (init wordsList)
        in rebuildSentenceFromWords s (lastW : middle ++ [first])
