module Tasks.Task10 (run) where

import Text.Types
import Text.Utils (splitByComma)
import qualified Data.Map.Strict as M
import Data.List (sortOn)
import Data.Ord (Down(..))

-- 10.	Існує текст та список слів. Для кожного слова із заданого списку знайти, скільки разів воно зустрічається в кожній пропозиції, і розсортувати слова зі спадання загальної кількості входжень.

run :: [Sentence] -> [String] -> String
run sentences args =
  case args of
    (listStr:_) ->
      let wordsList = filter (not . null) (splitByComma listStr)
          results   = map (analyzeWord sentences) wordsList
          sorted    = sortOn (Down . totalCount) results
      in formatOutput sorted
    _ ->
      "Task 10 usage: lab3 10 word1,word2,word3"

analyzeWord :: [Sentence] -> String -> (String, [Int], Int)
analyzeWord sentences word =
  let countsPerSentence = map (countInSentence word) sentences
      total = sum countsPerSentence
  in (word, countsPerSentence, total)

countInSentence :: String -> Sentence -> Int
countInSentence w (Sentence ws _) =
  length [ () | WordT x <- ws, x == w ]

totalCount :: (String, [Int], Int) -> Int
totalCount (_, _, t) = t

formatOutput :: [(String, [Int], Int)] -> String
formatOutput items =
  let header = "word | total | per sentence"
      lines' = map formatLine items
  in unlines (header : lines')

formatLine :: (String, [Int], Int) -> String
formatLine (w, perSentence, total) =
  w ++ " | " ++ show total ++ " | " ++ show perSentence