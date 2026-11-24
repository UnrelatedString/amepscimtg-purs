module Magic.Program
  ( Digit (..)
  , InstructionTriple (Inst)
  , Instruction (..)
  ) where

import Prelude

import Data.Enum (class Enum, class BoundedEnum, Cardinality (Cardinality), fromEnum)
import Data.Enum.Generic (genericPred, genericSucc, genericToEnum, genericFromEnum)
import Data.Foldable (class Foldable, intercalate)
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

data InstructionTriple a = Inst a a a
derive instance (Generic a _rep) => Generic (InstructionTriple a) _
derive instance Functor InstructionTriple
derive instance (Eq a) => Eq (InstructionTriple a)

instance (Show a, Generic a _rep) => Show (InstructionTriple a) where
  show = genericShow

instance Foldable InstructionTriple where
  foldr f b (Inst x y z) = f x $ f y $ f z b
  foldl f b (Inst x y z) = f (f (f b x) y) z
  foldMap f (Inst x y z) = f x <> f y <> f z

decimals :: InstructionTriple Digit -> String
decimals = intercalate " " <<< map decimal

newtype Reg = Reg Digit
derive newtype instance Eq Reg

newtype Val = Val Digit

-- TODO: extended instruction set from https://cyh31.neocities.org/amepscimtg/explanation ?
data Instruction
  = Set Reg Reg
  | Zero Reg
  | Add Reg Reg
  | Add1 Reg
  | Halve Reg
  | SubCond Reg Reg
  | Sub1Cond Reg
  | Mult Reg Reg
  | DivCeil Reg Reg
  | AInput Reg
  | BInput Reg
  | SetF Reg
  | SetNF Reg
  | Rand6 Reg
  | Rand20 Reg
  | NumBuild Val Val
  | Store Reg Reg
  | Load Reg Reg
  | JumpFwd Val
  | JumpBwd Val
  | JumpFwdNF Val
  | JumpBwdNF Val
  | JumpFwdF Val
  | JumpBwdF Val
  | CallFwd
  | Return Val
  | CallBwd
  | CallBwdR
  | FLess Reg Reg
  | FIsZero Reg
  | HaltD
  | HaltA
  | HaltB
