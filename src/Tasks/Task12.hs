module Tasks.Task12 (run) where

import Text.Types
import Text.Utils (safeReadInt, isConsonantStart, rebuildSentenceFromWords)

-- 12.	З тексту видалити всі слова заданої довжини, що починаються на приголосну літеру.

run :: [Sentence] -> [String] -> String
run sentences args =
  case args of
    (lenStr:_) ->
      case safeReadInt lenStr of
        Nothing ->
          "Task 12 error: word length must be an integer."
        Just len ->
          unlines (map (processSentence len) sentences)
    _ ->
      "Task 12 usage: lab3 12 <wordLength>"

processSentence :: Int -> Sentence -> String
processSentence len s@(Sentence ws _) =
  let wordsList = [ w | WordT w <- ws ]
      filtered =
        [ w
        | w <- wordsList
        , not (length w == len && isConsonantStart w)
        ]
  in rebuildSentenceFromWords s filtered
