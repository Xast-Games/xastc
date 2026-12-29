module Main (main) where
   
import qualified App
import qualified Codegen
import qualified EraseZero
import qualified Errors
import qualified Lowerer
import qualified Parser
import qualified SemAnalyzer

import Test.HUnit (runTestTT, Test (TestList, TestLabel), Counts (errors, failures))

main :: IO ()
main = do
   counts <- runTestTT tests
   if errors counts + failures counts == 0 
      then pure () 
      else fail "Tests failed"

tests :: Test
tests = TestList 
   [ TestLabel "Parser"       Parser.tests
   , TestLabel "SemAnalyzer"  SemAnalyzer.tests
   , TestLabel "EraseZero"    EraseZero.tests
   , TestLabel "Lowerer"      Lowerer.tests
   , TestLabel "Codegen"      Codegen.tests
   , TestLabel "Errors"       Errors.tests
   , TestLabel "App"          App.tests
   ]