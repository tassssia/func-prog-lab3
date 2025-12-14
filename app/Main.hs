module Main where

import System.Environment (getArgs)
import System.Exit (die)

import Text.Parse (toSentences)
import Text.Types (Sentence)

import qualified Tasks.Task01 as T1
import qualified Tasks.Task02 as T2
import qualified Tasks.Task03 as T3
import qualified Tasks.Task04 as T4
import qualified Tasks.Task05 as T5
import qualified Tasks.Task06 as T6
import qualified Tasks.Task07 as T7
import qualified Tasks.Task08 as T8
import qualified Tasks.Task09 as T9
import qualified Tasks.Task10 as T10
import qualified Tasks.Task11 as T11
import qualified Tasks.Task12 as T12
import qualified Tasks.Task13 as T13
import qualified Tasks.Task14 as T14
import qualified Tasks.Task15 as T15
import qualified Tasks.Task16 as T16

main :: IO ()
main = do
  args <- getArgs
  case args of
    (taskStr : restArgs) -> do
      txt <- readFile "data/book.txt"
      let sentences = toSentences txt
      putStrLn (dispatch taskStr sentences restArgs)
    _ ->
      die usage

dispatch :: String -> [Sentence] -> [String] -> String
dispatch task sentences args =
  case task of
    "1" -> T1.run sentences
    "2" -> T2.run sentences
    "3" -> T3.run sentences
    "4" -> T4.run sentences args
    "5" -> T5.run sentences
    "6" -> T6.run sentences
    "7" -> T7.run sentences
    "8" -> T8.run sentences
    "9" -> T9.run sentences args
    "10" -> T10.run sentences args
    "11" -> T11.run sentences args
    "12" -> T12.run sentences args
    "13" -> T13.run sentences args
    "14" -> T14.run sentences
    "15" -> T15.run sentences
    "16" -> T16.run sentences args
    _   -> "Unknown task number.\n\n" ++ usage

usage :: String
usage = unlines
  [ "Usage:"
  , "  lab3 <taskNumber> [taskArgs...]"
  , ""
  , "Examples:"
  , "  lab3 1"
  , "  lab3 4 3"
  ]
