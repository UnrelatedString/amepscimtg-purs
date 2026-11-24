module Magic.Program.Digit
  ( Digit
  , class Refine
  , refine
  ) where

import Prelude

data Digit
  = D0
  | D1
  | D2
  | D3
  | D4
  | D5
  | D6
  | D7
  | D8
  | D9
  | Da
  | Db

instance Show Digit where
  show D0 = "0"
  show D1 = "1"
  show D2 = "2"
  show D3 = "3"
  show D4 = "4"
  show D5 = "5"
  show D6 = "6"
  show D7 = "7"
  show D8 = "8"
  show D9 = "9"
  show Da = "10"
  show Db = "11"

-- I want to use int literals instead of constructors even though the @ makes it clunkier
class Refine :: Int -> Constraint
class Refine t where
  refine :: Digit

instance Refine 0 where
  refine = D0

instance Refine 1 where
  refine = D1

instance Refine 2 where
  refine = D2

instance Refine 3 where
  refine = D3

instance Refine 4 where
  refine = D4

instance Refine 5 where
  refine = D5

instance Refine 6 where
  refine = D6

instance Refine 7 where
  refine = D7

instance Refine 8 where
  refine = D8

instance Refine 9 where
  refine = D9

instance Refine 10 where
  refine = Da

instance Refine 11 where
  refine = Db
