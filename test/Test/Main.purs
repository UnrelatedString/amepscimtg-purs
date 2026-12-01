module Test.Main where

import Prelude

import Effect (Effect)
import Test.QuickCheck ((===))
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
  , mnemonic
  , assemble
  , program
  )

import Data.Maybe (Maybe (..))

main :: Effect Unit
main = runSpecAndExitProcess [prettyReporter] do
  roundTripPrograms

roundTripPrograms :: Spec Unit
roundTripPrograms = describe "Program encodings round trip faithfully" do
  it "Instruction <-> InstructionTriple" do
    quickCheck \x -> (assemble x >>= mnemonic) === Just x
  it "InstructionTriple <-> Instruction" do
    quickCheck \x -> (mnemonic x >>= assemble) === Just x
