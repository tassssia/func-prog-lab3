module Tasks.Task03 (run) where

import Text.Types
import qualified Data.Set as S

-- 3.	Знайти таке слово в першому реченні, якого немає в жодній з інших речень.

run :: [Sentence] -> String
run [] =
  "Text is empty."
run (first:rest) =
  let firstWords =
        [ w | WordT w <- sWords first ]

      otherWords =
        S.fromList
          [ w
          | Sentence ws _ <- rest
          , WordT w <- ws
          ]

      unique =
        [ w | w <- firstWords, not (S.member w otherWords) ]
  in case unique of
      []    -> "No word from the first sentence is unique."
      (w:_) -> "Word from the first sentence not found in other sentences: " ++ w
