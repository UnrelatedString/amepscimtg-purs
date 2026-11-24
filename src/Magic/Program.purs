module Magic.Program
  ( Digit (..)
  ) where

import Prelude

import Data.Enum (class Enum, class BoundedEnum, Cardinality (Cardinality), fromEnum)
import Data.Enum.Generic (genericPred, genericSucc, genericToEnum, genericFromEnum)
import Data.Foldable (intercalate)
import Data.Generic.Rep (class Generic)
import Data.Show.Generic (genericShow)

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
derive instance Generic Digit _
derive instance Eq Digit
derive instance Ord Digit

instance Show Digit where
  show = genericShow

instance Bounded Digit where
  bottom = D0
  top = Db

instance Enum Digit where
  pred = genericPred
  succ = genericSucc

instance BoundedEnum Digit where
  cardinality = Cardinality 12
  toEnum = genericToEnum
  fromEnum = genericFromEnum

decimal :: Digit -> String
decimal = fromEnum >>> show

data InstructionTriple = Inst Digit Digit Digit
derive instance Generic InstructionTriple _
derive instance Eq InstructionTriple

instance Show InstructionTriple where
  show = genericShow

decimals :: InstructionTriple -> String
decimals (Inst a b c) = intercalate " " $ decimal <$> [a,b,c]
