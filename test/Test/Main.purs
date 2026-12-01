module Test.Main where

import Prelude

import Effect (Effect)
import Test.QuickCheck ((===), (<?>))
import Test.Spec (Spec, describe, it)
import Test.Spec.QuickCheck (quickCheck)
import Test.Spec.Runner.Node (runSpecAndExitProcess)
import Test.Spec.Reporter.June.Pretty (prettyReporter)

import Magic.Program
  ( Digit (..)
  , InstructionTriple (Inst)
  , Instruction (..)
  , decimals
  , prettyInstruction
  , lines
  , mnemonic
  , assemble
  , program
  )

import Data.Either (Either (..))
import Data.Maybe (Maybe (..))
import Parsing (runParser)

main :: Effect Unit
main = runSpecAndExitProcess [prettyReporter] do
  roundTripPrograms

roundTripPrograms :: Spec Unit
roundTripPrograms = describe "Program encodings round trip faithfully" do
  it "Instruction <-> InstructionTriple" do
    quickCheck \x -> (assemble x >>= mnemonic) === Just x
  it "InstructionTriple <-> Instruction" do
    quickCheck \x -> (mnemonic x >>= assemble) === Just x
  it "Array Instruction <-> String" do
    quickCheck \x -> (map _.i <$> runParser (lines $ prettyInstruction <$> x) program) === Right x -- <?> (lines $ prettyInstruction <$> x)
