module Magic.Program
  ( Digit (..)
  , InstructionTriple (Inst)
  , Instruction (..)
  , mnemonic
  ) where

import Prelude

import Data.Enum (class Enum, class BoundedEnum, Cardinality (Cardinality), fromEnum)
import Data.Enum.Generic (genericPred, genericSucc, genericToEnum, genericFromEnum)
import Data.Foldable (class Foldable, intercalate)
import Data.Generic.Rep (class Generic)
import Data.Maybe (Maybe (..))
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

uncurryInst :: forall a b. (a -> a -> a -> b) -> InstructionTriple a -> b
uncurryInst f (Inst x y z) = f x y z

decimals :: InstructionTriple Digit -> String
decimals = intercalate " " <<< map decimal

-- TODO: extended instruction set from https://cyh31.neocities.org/amepscimtg/explanation ?
data Instruction
  = Set Digit Digit
  | Zero Digit
  | Add Digit Digit
  | Add1 Digit
  | Halve Digit
  | SubCond Digit Digit
  | Sub1Cond Digit
  | Mult Digit Digit
  | DivCeil Digit Digit
  | AInput Digit
  | BInput Digit
  | SetF Digit
  | SetNF Digit
  | Rand6 Digit
  | Rand20 Digit
  | NumBuild Digit Digit
  | Store Digit Digit
  | Load Digit Digit
  | JumpFwd Digit
  | JumpBwd Digit
  | JumpFwdNF Digit
  | JumpBwdNF Digit
  | JumpFwdF Digit
  | JumpBwdF Digit
  | CallFwd
  | Return Digit
  | CallBwd
  | CallBwdR
  | FLess Digit Digit
  | FIsZero Digit
  | HaltD
  | HaltA
  | HaltB

derive instance Generic Instruction _

instance Show Instruction where
  show = genericShow

mnemonic :: InstructionTriple Digit -> Maybe Instruction
mnemonic = uncurryInst m
  where
  m D5 y z
    | y /= z = Just $ Set y z
    | otherwise = Just $ Zero y
  m D0 y z = Just $ Add y z
  m D4 D1 z = Just $ Add1 z
  m D4 D2 z = Just $ Halve z
  m D1 y z
    | y /= z = Just $ SubCond z y
    | otherwise = Just $ Sub1Cond z
  m D6 y z = Just $ Mult z y
  m D7 y z = Just $ DivCeil y z
  m D2 y D0 = Just $ AInput y
  m D2 y D1 = Just $ BInput y
  m D2 y D2 = Just $ SetF y
  m D2 y D3 = Just $ SetNF y
  m D2 y D4 = Just $ Rand6 y
  m D2 y D5 = Just $ Rand20 y
  m Da y z = Just $ NumBuild y z
  m D8 y z = Just $ Store z y
  m D9 y z = Just $ Load y z
  m D3 D0 z = Just $ JumpFwd z
  m D3 D1 z = Just $ JumpBwd z
  m D3 D2 z = Just $ JumpFwdNF z
  m D3 D3 z = Just $ JumpBwdNF z
  m D3 D4 z = Just $ JumpFwdF z
  m D3 D5 z = Just $ JumpBwdF z
  m D3 D6 D0 = Just $ CallFwd
  m D3 D7 z = Just $ Return z
  m D3 D6 D1 = Just $ CallBwd
  m D3 D6 D2 = Just $ CallBwdR
  m Db y z
    | y /= z = Just $ FLess z y
    | otherwise = Just $ FIsZero z
  m D4 D0 D0 = Just $ HaltD
  m D4 D0 D1 = Just $ HaltA
  m D4 D0 D2 = Just $ HaltB
  m _ _ _ = Nothing
