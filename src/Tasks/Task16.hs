module Tasks.Task16 (run) where

import Text.Types
import Text.Utils (safeReadInt, rebuildSentenceFromWords)

-- 16.	У деякій пропозиції тексту слова заданої довжини замінити вказаним підрядком, довжина якого може не збігатися з довжиною слова.

run :: [Sentence] -> [String] -> String
run sentences args =
  case args of
    (idxStr:lenStr:subStr:_) ->
      case (safeReadInt idxStr, safeReadInt lenStr) of
        (Just idx, Just len) ->
          if idx < 1 || idx > length sentences
            then "Task 16 error: sentence index out of range."
            else
              let result =
                    [ if i == idx
                        then processSentence len subStr s
                        else rebuildSentenceFromWords s [ w | WordT w <- sWords s ]
                    | (i, s) <- zip [1..] sentences
                    ]
              in unlines result
        _ ->
          "Task 16 error: sentence index and word length must be integers."
    _ ->
      "Task 16 usage: lab3 16 <sentenceIndex> <wordLength> <substring>"

processSentence :: Int -> String -> Sentence -> String
processSentence len sub s@(Sentence ws _) =
  let wordsList = [ w | WordT w <- ws ]
      replaced =
        [ if length w == len then sub else w
        | w <- wordsList
        ]
  in rebuildSentenceFromWords s replaced
