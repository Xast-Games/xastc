{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
module Lowerer where

import qualified Data.Text as T

import Data.Text (Text)

import Test.HUnit

import Xast.AST (Ident (..), Type (..))
import Xast.Lowerer.EraseZero (EraseResult (..), eraseZeroSized)
import Xast.Lowerer.Pass (lowerPrograms)
import Xast.Lowerer.Types
import Xast.SemAnalyzer.Types (AnalysisResult)

import qualified SemAnalyzer as Analyzer

tests :: Test
tests = TestList
   [ TestLabel "Tuples" tupleTests
   , TestLabel "Tuples with zero-sized elements" zeroSizedElementTests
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

   , named "a tuple pattern in a let reads the elements it binds" $ assertCounts
         [ "fn swap ((Int, Flag)) -> (Flag, Int);"
         , "fn swap p = let (a, b) = p in (b, a);"
         ]
         "T_swap" InstructionCounts { constructs = 1, fields = 2, matches = 0 }

   , named "a wildcard in a let reads nothing" $ assertCounts
         [ "fn first ((Int, Flag)) -> Int;"
         , "fn first p = let (a, _) = p in a;"
         ]
         "T_first" InstructionCounts { constructs = 0, fields = 1, matches = 0 }

   , named "a let takes a tuple inside a tuple apart level by level" $ assertCounts
         [ "fn inner (((Int, Int), Int)) -> Int;"
         , "fn inner p = let ((a, b), c) = p in a;"
         ]
         "T_inner" InstructionCounts { constructs = 0, fields = 4, matches = 0 }

   , named "a let takes the only constructor of a type apart" $ assertCounts
         [ "@Pod type Wrap = Wrap Int;"
         , "fn unwrap (Wrap) -> Int;"
         , "fn unwrap w = let (Wrap n) = w in n;"
         ]
         "T_unwrap" InstructionCounts { constructs = 0, fields = 1, matches = 0 }

   , named "an element of a tuple is one field read" $ assertCounts
         [ "fn second ((Int, Flag)) -> Flag;"
         , "fn second p = p.1;"
         ]
         "T_second" InstructionCounts { constructs = 0, fields = 1, matches = 0 }

   , named "an element of an element is read level by level" $ assertCounts
         [ "fn deep (((Int, Int), Int)) -> Int;"
         , "fn deep p = p.0.1;"
         ]
         "T_deep" InstructionCounts { constructs = 0, fields = 2, matches = 0 }

   , named "a matched tuple of expressions with a name for the whole is built" $ assertCounts
         [ "fn whole (Int, Flag) -> (Int, Flag);"
         , "fn whole a b = match (a, b) with t -> t;"
         ]
         "T_whole" InstructionCounts { constructs = 1, fields = 0, matches = 0 }

   , named "a tuple pattern next to a name for the whole tuple" $ assertCounts
         [ "fn mixed (Int, Flag) -> Int;"
         , "fn mixed a b = match (a, b) with (x, _) -> x;"
         ]
         "T_mixed" InstructionCounts { constructs = 0, fields = 0, matches = 0 }
   ]

-- | Tuples after the erasure: the lowering and the erasure agree on the names of their fields.
zeroSizedElementTests :: Test
zeroSizedElementTests = TestList
   [ named "a zero-sized element is dropped from the tuple type" $ do
         erased <- lowerAndErase zeroSizedDeclarations
         let tupleTypes = filter (\typeDef -> "tup2_" `T.isPrefixOf` typeDef.name.text) erased.types
         assertEqual "field names of the tuple type"
            [["_1"]]
            [ [field.name.inner | field <- ctor.fields] | typeDef <- tupleTypes, ctor <- typeDef.ctors ]

   , named "a tuple is built from the elements that remain" $ do
         build <- erasedFunction "T_build"
         assertEqual "arguments of the construction" [1] (constructArguments build)

   , named "a remaining element is read by its own field" $ do
         keep <- erasedFunction "T_keep"
         assertEqual "fields read" ["_1"] (readFieldNames keep)

   , named "a zero-sized element is not read at all" $ do
         mark <- erasedFunction "T_mark"
         assertEqual "fields read" [] (readFieldNames mark)
         assertEqual "result type" (TyTuple []) mark.retTy
   ]

-- | A tuple whose first element has no size.
zeroSizedDeclarations :: [Text]
zeroSizedDeclarations =
   [ "@Pod type Marker = Marker;"
   , "fn build (Marker, Int) -> (Marker, Int);"
   , "fn build m n = (m, n);"
   , "fn keep ((Marker, Int)) -> Int;"
   , "fn keep p = p.1;"
   , "fn mark ((Marker, Int)) -> Marker;"
   , "fn mark p = p.0;"
   ]

erasedFunction :: Text -> IO KirFunction
erasedFunction name = do
   erased <- lowerAndErase zeroSizedDeclarations
   let functions = concatMap (.functions) erased.programs
   case filter (\function -> function.name.text == name) functions of
      [function] -> pure function
      found      -> assertFailure
         ("expected one function " <> T.unpack name <> ", found " <> show (map (.name.text) found))

-- | The number of arguments of every construction in the function.
constructArguments :: KirFunction -> [Int]
constructArguments function =
   [ length args | KirConstruct { args } <- function.body.instructs ]

-- | The names of the fields the function reads.
readFieldNames :: KirFunction -> [Text]
readFieldNames function =
   [ fieldName.inner | KirField { fieldName } <- function.body.instructs ]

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

-- | The analysis of module @T@ with the given declarations, which it must accept.
analyzed :: [Text] -> IO AnalysisResult
analyzed declarations = Analyzer.analyze (Analyzer.inModule (flagType : declarations)) >>= \case
   Left errors    -> assertFailure ("unexpected errors: " <> show errors)
   Right analysis -> pure analysis

lowerFunctions :: [Text] -> IO [KirFunction]
lowerFunctions declarations = do
   analysis <- analyzed declarations
   let (kiras, _, _) = lowerPrograms analysis
   pure (concatMap (.functions) kiras)

-- | The lowered program after the zero-sized values were erased from it.
lowerAndErase :: [Text] -> IO EraseResult
lowerAndErase declarations = do
   analysis <- analyzed declarations
   let (kiras, typeDefs, _) = lowerPrograms analysis
   pure (eraseZeroSized kiras typeDefs)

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
