module Magic.Program
  ( Digit (..)
  , InstructionTriple (Inst)
  , Reg (Reg)
  , Lit (Lit)
  , Instruction (..)
  , decimals
  , prettyInstruction
  , lines
  , mnemonic
  , assemble
  , program
  ) where

import Prelude

import Control.Alternative ((<|>))
import Control.Monad.Loops (untilJust)
import Data.Array as Array
import Data.Enum (class Enum, class BoundedEnum, Cardinality (Cardinality), fromEnum, toEnum)
import Data.Enum.Generic (genericPred, genericSucc, genericToEnum, genericFromEnum)
import Data.Foldable (class Foldable, intercalate)
import Data.Function (on)
import Data.Generic.Rep (class Generic)
import Data.Generic.Rep as Rep
import Data.Maybe (Maybe (..))
import Data.Show.Generic (genericShow)
import Data.Symbol (class IsSymbol, reflectSymbol)
import Parsing (ParserT, Position)
import Parsing as P
import Parsing.Combinators as PC
import Parsing.Combinators.Array as PCA
import Parsing.String as PS
import Parsing.String.Basic as PSB
import Safe.Coerce (coerce)
import Test.QuickCheck.Arbitrary (class Arbitrary, genericArbitrary)
import Type.Proxy (Proxy (..))

class Canonical a where
  canonical :: a -> String
  parse :: forall m. Monad m => ParserT String m a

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

instance Arbitrary Digit where
  arbitrary = genericArbitrary

decimal :: Digit -> String
decimal = fromEnum >>> show

instance Canonical Digit where
  canonical = decimal
  parse = value

data InstructionTriple a = Inst a a a
derive instance Generic (InstructionTriple a) _
derive instance Functor InstructionTriple
derive instance (Eq a) => Eq (InstructionTriple a)

instance Show a => Show (InstructionTriple a) where
  show = genericShow

instance Foldable InstructionTriple where
  foldr f b (Inst x y z) = f x $ f y $ f z b
  foldl f b (Inst x y z) = f (f (f b x) y) z
  foldMap f (Inst x y z) = f x <> f y <> f z

instance Arbitrary (InstructionTriple Digit) where
  arbitrary = untilJust do
    x <- genericArbitrary
    pure $ mnemonic x $> x

uncurryInst :: forall a b. (a -> a -> a -> b) -> InstructionTriple a -> b
uncurryInst f (Inst x y z) = f x y z

decimals :: InstructionTriple Digit -> String
decimals = intercalate " " <<< map decimal

instance Canonical (InstructionTriple Digit) where
  canonical = decimals
  parse = instructionTriple

newtype Reg = Reg Digit
derive instance Generic Reg _
derive newtype instance Eq Reg
derive newtype instance Ord Reg
derive newtype instance Bounded Reg
derive newtype instance Enum Reg
derive newtype instance BoundedEnum Reg
derive newtype instance Arbitrary Reg

instance Show Reg where
  show = genericShow

instance Canonical Reg where
  canonical (Reg d) = "r" <> canonical d
  parse = register

newtype Lit = Lit Digit
derive instance Generic Lit _
derive newtype instance Eq Lit
derive newtype instance Ord Lit
derive newtype instance Bounded Lit
derive newtype instance Enum Lit
derive newtype instance BoundedEnum Lit
derive newtype instance Arbitrary Lit

instance Show Lit where
  show = genericShow

instance Canonical Lit where
  canonical (Lit d) = canonical d
  parse = literal

-- TODO: extended instruction set from https://cyh31.neocities.org/amepscimtg/explanation ?
data Instruction l r
  = Set r r
  | Zero r
  | Add r r
  | Add1 r
  | Halve r
  | SubCond r r
  | Sub1Cond r
  | Mult r r
  | DivCeil r r
  | AInput r
  | BInput r
  | SetF r
  | SetNF r
  | Rand6 r
  | Rand20 r
  | NumBuild l l
  | Store r r
  | Load r r
  | JumpFwd l
  | JumpBwd l
  | JumpFwdNF l
  | JumpBwdNF l
  | JumpFwdF l
  | JumpBwdF l
  | CallFwd
  | Return l
  | CallBwd
  | CallBwdR
  | FLess r r
  | FIsZero r
  | HaltD
  | HaltA
  | HaltB

derive instance Generic (Instruction l r) _
derive instance (Eq l, Eq r) => Eq (Instruction l r)

instance (Show l, Show r) => Show (Instruction l r) where
  show = genericShow

instance Arbitrary (Instruction Lit Reg) where
  arbitrary = untilJust do
    x <- genericArbitrary
    pure $ validateRepresentable x $> x

prettyInstruction :: Instruction Lit Reg -> String
prettyInstruction = hemicanonical <<< Rep.from

-- what the FUCK am i DOING
class Hemicanonical x where
  hemicanonical :: x -> String

instance Canonical x => Hemicanonical (Rep.Argument x) where
  hemicanonical (Rep.Argument x) = " " <> canonical x

instance (Hemicanonical x, IsSymbol s) => Hemicanonical (Rep.Constructor s x) where
  hemicanonical (Rep.Constructor x) = reflectSymbol (Proxy@s) <> hemicanonical x

instance (Hemicanonical x, Hemicanonical y) => Hemicanonical (Rep.Sum x y) where
  hemicanonical (Rep.Inl x) = hemicanonical x
  hemicanonical (Rep.Inr y) = hemicanonical y

instance (Hemicanonical x, Hemicanonical y) => Hemicanonical (Rep.Product x y) where
  hemicanonical (Rep.Product x y) = hemicanonical x <> " " <> hemicanonical y

instance Hemicanonical Rep.NoArguments where
  hemicanonical _ = ""

instance Canonical (Instruction Lit Reg) where
  canonical = prettyInstruction
  parse = instruction

lines :: forall f. Foldable f => f String -> String
lines = intercalate "\n"

mnemonic :: InstructionTriple Digit -> Maybe (Instruction Lit Reg)
mnemonic = coerce <<< uncurryInst m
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

-- only failure mode is impossible equal operands so richer error reporting can be punted to parser
validateRepresentable :: forall l r. Eq r => Instruction l r -> Maybe (Instruction l r)
validateRepresentable (Set y z) | y == z = Nothing
validateRepresentable (SubCond y z) | y == z = Nothing
validateRepresentable (FLess z y) | y == z = Nothing
validateRepresentable i = Just i

assemble :: Instruction Lit Reg -> Maybe (InstructionTriple Digit)
assemble = map (coerce a) <<< validateRepresentable
  where
  a :: Instruction Digit Digit -> InstructionTriple Digit
  a (Set y z) = Inst D5 y z
  a (Zero y) = Inst D5 y y
  a (Add y z) = Inst D0 y z
  a (Add1 z) = Inst D4 D1 z
  a (Halve z) = Inst D4 D2 z
  a (SubCond z y) = Inst D1 y z
  a (Sub1Cond z) = Inst D1 z z
  a (Mult z y) = Inst D6 y z
  a (DivCeil y z) = Inst D7 y z
  a (AInput y) = Inst D2 y D0
  a (BInput y) = Inst D2 y D1
  a (SetF y) = Inst D2 y D2
  a (SetNF y) = Inst D2 y D3
  a (Rand6 y) = Inst D2 y D4
  a (Rand20 y) = Inst D2 y D5
  a (NumBuild y z) = Inst Da y z
  a (Store z y) = Inst D8 y z
  a (Load y z) = Inst D9 y z
  a (JumpFwd z) = Inst D3 D0 z
  a (JumpBwd z) = Inst D3 D1 z
  a (JumpFwdNF z) = Inst D3 D2 z
  a (JumpBwdNF z) = Inst D3 D3 z
  a (JumpFwdF z) = Inst D3 D4 z
  a (JumpBwdF z) = Inst D3 D5 z
  a CallFwd = Inst D3 D6 D0
  a (Return z) = Inst D3 D7 z
  a CallBwd = Inst D3 D6 D1
  a CallBwdR = Inst D3 D6 D2
  a (FLess z y) = Inst Db y z
  a (FIsZero z) = Inst Db z z
  a HaltD = Inst D4 D0 D0
  a HaltA = Inst D4 D0 D1
  a HaltB = Inst D4 D0 D2

number :: forall m. ParserT String m Int
number = flip PC.chainl1 (pure $ (+) <$> (10 * _)) $ ((_ - 48) <<< fromEnum) <$> PSB.digit

register :: forall m. Monad m => ParserT String m Reg
register = do
  void $ PS.char 'r'
  n <- number
  P.liftMaybe (\_ -> "Register " <> show n <> " out of range [0..11]") $ toEnum n

value :: forall m. Monad m => ParserT String m Digit
value = do
  n <- number
  P.liftMaybe (\_ -> "Value " <> show n <> " out of range [0..11]") $ toEnum n

literal :: forall m. Monad m => ParserT String m Lit
literal = Lit <$> value

literal' :: forall m. Monad m => ParserT String m Lit
literal' = PS.string "r0" $> Lit D0 <|> literal <* PC.optional (PS.string "'")

arg :: forall m a. Monad m => ParserT String m a -> ParserT String m a
arg p = PC.tryRethrow $ PC.skipMany1 PSB.space *> p

op :: forall m a. Monad m => String -> a -> ParserT String m a
op s c = PS.string s $> c

explicitR0Op :: forall m l r. Monad m => String -> Instruction l r -> ParserT String m (Instruction l r)
explicitR0Op name c = do
  void $ PS.string name
  PC.optional
    $ PC.withErrorMessage (arg $ PS.string "r0")
    $ "Register can only be r0 for operation " <> name
  pure c

-- NO GENERIC SHENANIGANS
instruction :: forall m. Monad m => ParserT String m (Instruction Lit Reg)
instruction
  =   op "Set" Set <*> arg register <*> arg register
  <|> op "Zero" Zero <*> arg register
  <|> op "Add" Add <*> arg register <*> arg register
  <|> op "Add1" Add1 <*> arg register
  <|> op "Halve" Halve <*> arg register
  <|> op "SubCond" SubCond <*> arg register <*> arg register
  <|> op "Sub1Cond" Sub1Cond <*> arg register
  <|> op "Mult" Mult <*> arg register <*> arg register
  <|> op "DivCeil" DivCeil <*> arg register <*> arg register
  <|> op "AInput" AInput <*> arg register
  <|> op "BInput" BInput <*> arg register
  <|> op "SetF" SetF <*> arg register
  <|> op "SetNF" SetNF <*> arg register
  <|> op "Rand6" Rand6 <*> arg register
  <|> op "Rand20" Rand20 <*> arg register
  <|> numBuildFormats
  <|> op "Store" Store <*> arg register <*> arg register
  <|> op "Load" Load <*> arg register <*> arg register
  <|> op "JumpFwd" JumpFwd <*> arg literal'
  <|> op "JumpBwd" JumpBwd <*> arg literal'
  <|> op "JumpFwdNF" JumpFwdNF <*> arg literal'
  <|> op "JumpBwdNF" JumpBwdNF <*> arg literal'
  <|> op "JumpFwdF" JumpFwdF <*> arg literal'
  <|> op "JumpBwdF" JumpBwdF <*> arg literal'
  <|> explicitR0Op "CallFwd" CallFwd
  <|> op "Return" Return <*> arg literal'
  <|> explicitR0Op "CallBwd" CallBwd
  <|> explicitR0Op "CallBwdR" CallBwdR
  <|> op "FLess" FLess <*> arg register <*> arg register
  <|> op "FIsZero" FIsZero <*> arg register
  <|> op "HaltD" HaltD
  <|> op "HaltA" HaltA
  <|> op "HaltB" HaltB
  <|> rawInstruction

instructionTriple :: forall m. Monad m => ParserT String m (InstructionTriple Digit)
instructionTriple = Inst <$> arg value <*> arg value <*> arg value

rawInstruction :: forall m. Monad m => ParserT String m (Instruction Lit Reg)
rawInstruction = instructionTriple >>=
  \inst -> P.liftMaybe
    (\_ -> "Invalid instruction " <> decimals inst)
    $ mnemonic inst

numBuildFormats :: forall m. Monad m => ParserT String m (Instruction Lit Reg)
numBuildFormats = PS.string "NumBuild" *> arg
  ( PS.string "12*" *> map NumBuild literal <*> (PS.string "+" *> literal)
  <|> NumBuild <$> literal <*> arg literal
  )

comment :: forall m. Monad m => ParserT String m Unit
comment
  =   (PS.string "//" <|> PS.string "--") *> PC.skipMany (PS.satisfy (_ /= '\n'))
  <|> PS.string "/*" *> void (PCA.manyTill_ PS.anyCodePoint $ PS.string "*/")
  <|> PS.string "{-" *> void (PCA.manyTill_ PS.anyCodePoint $ PS.string "-}")

type SpannedInstruction =
  { begin :: Position
  , end :: Position
  , i :: Instruction Lit Reg
  }

spannedInstruction :: forall m. Monad m => ParserT String m SpannedInstruction
spannedInstruction = do
  begin <- P.position
  i <- instruction
  end <- P.position
  void
    $ P.liftMaybe (\_ -> "Arguments cannot be equal")
    $ validateRepresentable i
  pure {begin, end, i}

program :: forall m. Monad m => ParserT String m (Array SpannedInstruction)
program = map Array.fromFoldable $ PC.skipMany nonCode *> (PC.sepEndBy spannedInstruction $ PC.skipMany1 nonCode)
  where
  nonCode = void PSB.space <|> comment
