{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
module Lowerer where

import qualified Data.Text as T

import Data.Text (Text)

import Test.HUnit

import Xast.Lowerer.Pass (lowerPrograms)
import Xast.Lowerer.Types

import qualified SemAnalyzer as Analyzer

tests :: Test
tests = TestList
   [ TestLabel "Tuples" tupleTests
   ]

tupleTests :: Test
tupleTests = TestList
   [ named "a tuple value is built by one constructor" $ assertCounts
         ["fn pair (Int, Flag) -> (Int, Flag);"
         , "fn pair a b = (a, b);"
         ]
         "T_pair" InstructionCounts { constructs = 1, fields = 0, matches = 0 }

   , named "a tuple pattern reads every element it binds" $ assertCounts
         [ "fn swap ((Int, Flag)) -> (Flag, Int);"
         , "fn swap p = match p with (a, b) -> (b, a);"
         ]
         "T_swap" InstructionCounts { constructs = 1, fields = 2, matches = 0 }

   , named "a tuple pattern in a parameter is the same as in a match" $ assertCounts
         [ "fn swap ((Int, Flag)) -> (Flag, Int);"
         , "fn swap (a, b) = (b, a);"
         ]
         "T_swap" InstructionCounts { constructs = 1, fields = 2, matches = 0 }

   , named "a wildcard element is not read" $ assertCounts
         [ "fn first ((Int, Flag)) -> Int;"
         , "fn first (a, _) = a;"
         ]
         "T_first" InstructionCounts { constructs = 0, fields = 1, matches = 0 }

   , named "a tuple inside a tuple is taken apart level by level" $ assertCounts
         [ "fn inner (((Int, Int), Int)) -> Int;"
         , "fn inner ((a, b), c) = a;"
         ]
         "T_inner" InstructionCounts { constructs = 0, fields = 4, matches = 0 }

   , named "a matched tuple of expressions needs no tuple at all" $ assertCounts
         [ "fn pairs (Int, Int) -> (Int, Int);"
         , "fn pairs a b = match (a, b) with (x, y) -> (y, x);"
         ]
         "T_pairs" InstructionCounts { constructs = 1, fields = 0, matches = 0 }

   , named "a tuple of a generic function is taken apart in its instance" $ assertCounts
         [ "fn twice ((a, a)) -> (a, a);"
         , "fn twice (x, y) = (y, x);"
         , "fn useTwice (Int, Int) -> (Int, Int);"
         , "fn useTwice a b = twice (a, b);"
         ]
         "T_twice_T_Int" InstructionCounts { constructs = 1, fields = 2, matches = 0 }
   ]

-- | How many instructions of each kind a function has.
data InstructionCounts = InstructionCounts
   { constructs :: Int
   , fields     :: Int
   , matches    :: Int
   }
   deriving (Eq, Show)

-- | The named function of the lowered program has exactly these instructions.
assertCounts
   :: [Text]   -- ^ declarations of module @T@
   -> Text     -- ^ the function, e.g. @T_swap@
   -> InstructionCounts
   -> Assertion
assertCounts declarations name expected = do
   functions <- lowerFunctions declarations
   case filter (\function -> function.name.text == name) functions of
      [function] -> assertEqual "instructions" expected (countInstructions function.body.instructs)
      found      -> assertFailure
         ("expected one function " <> T.unpack name <> ", found " <> show (map (.name.text) found))

-- | A second copyable type, to tell tuple elements apart.
flagType :: Text
flagType = "@Pod extern type Flag;"

lowerFunctions :: [Text] -> IO [KirFunction]
lowerFunctions declarations = Analyzer.analyze (Analyzer.inModule (flagType : declarations)) >>= \case
   Left errors -> assertFailure ("unexpected errors: " <> show errors)
   Right analysis ->
      let (kiras, _, _) = lowerPrograms analysis
      in pure (concatMap (.functions) kiras)

countInstructions :: [KirInstruct] -> InstructionCounts
countInstructions instructions = InstructionCounts
   { constructs = length (filter isConstruct instructions)
   , fields     = length (filter isField instructions)
   , matches    = length (filter isMatch instructions)
   }

isConstruct, isField, isMatch :: KirInstruct -> Bool
isConstruct = \case { KirConstruct {} -> True; _ -> False }
isField     = \case { KirField {}     -> True; _ -> False }
isMatch     = \case { KirMatch {}     -> True; _ -> False }

named :: String -> Assertion -> Test
named label assertion = TestLabel label (TestCase assertion)
