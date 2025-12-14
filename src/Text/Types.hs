module Text.Types where

newtype Symbol = Symbol { unSymbol :: Char } deriving (Eq, Ord, Show)

newtype WordT = WordT { unWord :: String } deriving (Eq, Ord, Show)

data Punctuation
  = Dot | Comma | Excl | Quest | Colon | Semi | Dash | Quote | ParenL | ParenR
  deriving (Eq, Ord, Show)

data Sentence = Sentence
  { sWords :: [WordT]
  , sEnd   :: Maybe Char
  } deriving (Eq, Show)
