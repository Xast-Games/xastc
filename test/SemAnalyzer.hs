{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
module SemAnalyzer where

import qualified Data.Map as M
import qualified Data.Set as S
import qualified Data.Text as T

import Control.Monad (unless)
import Control.Monad.Except (runExceptT)

import Data.Either (lefts, rights)
import Data.IORef (modifyIORef, newIORef, readIORef)
import Data.List (intercalate)
import Data.Text (Text)

import System.Timeout (timeout)

import Test.HUnit

import Xast.AST
   ( PackageName, stdPackageName, Program (..), ModuleDef (..), Ident (..)
   , Expr (..), Stmt (..), Func (..), FuncImpl (..)
   , LivenessAnalyzed (..), NoMoveCause (..), NoMoveOutcome (..), OwnershipDecision (..)
   , SecondNameKind (..), Type (..)
   )
import Xast.Codegen.C.Intrinsics (intrinsicBodies)
import Xast.Error.Types
import Xast.Intrinsics (intrinsicArities)
import Xast.Parser.Program (parseProgram)
import Xast.SemAnalyzer.Declare (hasMisplacedPrime)
import Xast.SemAnalyzer.Pass (fullAnalysis)
import Xast.SemAnalyzer.Types (AnalysisResult (..))
import Xast.Utils.Compiler (Target (Target64))

tests :: Test
tests = TestList
   [ TestLabel "Accepted programs"    acceptedTests
   , TestLabel "Declarations"         declarationTests
   , TestLabel "Imports"              importTests
   , TestLabel "Re-exports"           reexportTests
   , TestLabel "Name resolution"      nameResolutionTests
   , TestLabel "Type checking"        typeCheckingTests
   , TestLabel "Intrinsic constraints" constraintTests
   , TestLabel "Intrinsic declarations" intrinsicDeclarationTests
   , TestLabel "Match exhaustiveness" exhaustivenessTests
   , TestLabel "Unreachable patterns" reachabilityTests
   , TestLabel "Integer bounds"       integerBoundsTests
   , TestLabel "Unique variants"      uniqueVariantTests
   , TestLabel "Copyability"          copyabilityTests
   , TestLabel "Copy requirements"    copyRequirementTests
   , TestLabel "Lambda captures"      lambdaCaptureTests
   , TestLabel "Arity of functions"   arityTests
   , TestLabel "Field paths"          fieldPathTests
   , TestLabel "Hand-back"            handBackTests
   , TestLabel "Parameter modes"      parameterModeTests
   , TestLabel "Systems"              systemTests
   , TestLabel "System signatures"    systemSignatureTests
   , TestLabel "Bundles"              bundleTests
   ]

acceptedTests :: Test
acceptedTests = TestList
   [ named "constant function" $ assertAnalyzes $ inModule
      [ "fn f () -> Int;"
      , "fn f = 1;"
      ]

   , named "arithmetic through an extern function" $ assertAnalyzes $ inModule
      [ "fn f (Int) -> Int;"
      , "fn f x = x + 1;"
      ]

   , named "function with several clauses" $ assertAnalyzes $ inModule
      [ "fn f (Bool) -> Int;"
      , "fn f True = 1;"
      , "fn f False = 0;"
      ]

   , named "record construction and field access" $ assertAnalyzes $ inModule
      [ "type P = P { x : Int };"
      , "fn f (P) -> Int;"
      , "fn f p = p.x;"
      , "fn g () -> P;"
      , "fn g = P { x = 1 };"
      ]

   , named "a function without parameters is called with ()" $ assertAnalyzes $ inModule
      [ "fn g () -> Int;"
      , "fn g = 1;"
      , "fn f () -> Int;"
      , "fn f = g () + g ();"
      ]

   , named "a parameter without parameters is called with ()" $ assertAnalyzes $ inModule
      [ "fn f (fn() -> Int) -> Int;"
      , "fn f make = make () + 1;"
      ]

   , named "applied lambda" $ assertAnalyzes $ inModule
      [ "fn f () -> Int;"
      , "fn f = (.\\x -> x) 1;"
      ]

   , named "let bound function used at two types" $ assertAnalyzes $ inModule
      [ "fn f () -> Int;"
      , "fn f = let id = .\\x -> x, let a = id True, let b = id 12 in b;"
      ]

   , named "function bound by a tuple pattern used at two types" $ assertAnalyzes $ inModule
      [ "fn f () -> Int;"
      , "fn f = let (g, h) = (.\\x -> x, .\\y -> y), let a = g True, let b = g 12 in b;"
      ]

   , named "list literal" $ assertAnalyzes $ inModule
      [ "extern type List a;"
      , "fn f () -> Int;"
      , "fn f = match [1, 2] with _ -> 1;"
      ]
   ]

declarationTests :: Test
declarationTests = TestList
   [ named "type declared twice" $ assertRejected isTypeRedeclaration $ inModule
      [ "type Bool = A;" ]

   , named "constructor declared twice in a type" $ assertRejected isCtorRedeclaration $ inModule
      [ "type X = A | A;" ]

   , named "extern type declared twice" $ assertRejected isExternTypeRedeclaration $ inModule
      [ "@Pod extern type Int;" ]

   , named "extern function declared twice" $ assertRejected isExternFnRedeclaration $ inModule
      [ "extern fn opAdd(Int, Int) -> Int;" ]

   , named "function signature declared twice" $ assertRejected isFnRedeclaration $ inModule
      [ "fn g () -> Int;"
      , "fn g () -> Bool;"
      , "fn g = 1;"
      ]

   , named "implementation without a signature" $ assertRejected isMissingFnDef $ inModule
      [ "fn g = 1;" ]

   , named "signature without an implementation" $ assertRejected isMissingFnImpls $ inModule
      [ "fn g () -> Int;" ]

   , named "plain tag type" $ assertAnalyzes $ inModule
      [ "@Tag type Marker = Marker;" ]

   , named "tag type with type parameters" $ assertRejected isInvalidTagType $ inModule
      [ "@Tag type Marker a = Marker;" ]

   , named "tag type with constructor fields" $ assertRejected isInvalidTagType $ inModule
      [ "@Tag type Marker = Marker Int;" ]

   , named "tag type with several constructors" $ assertRejected isInvalidTagType $ inModule
      [ "@Tag type Marker = A | B;" ]

   , named "permanent resource" $ assertAnalyzes $ inModule
      [ "@Resource @Permanent type Console = Console;" ]

   , named "permanent type that is not a resource" $ assertRejected isPermanentNotResource $ inModule
      [ "@Permanent type Console = Console;" ]

   , named "permanent resource with data" $ assertRejected isPermanentWithData $ inModule
      [ "@Resource @Permanent type Time = Time Int;" ]
   ]

importTests :: Test
importTests = TestList
   [ named "import everything from another module" $ assertAnalyzes
      [ moduleSource
         [ "module A exports *"
         , "@Pod extern type Int;"
         , "fn inc (Int) -> Int;"
         , "fn inc x = x;"
         ]
      , moduleSource
         [ "module B exports *"
         , "use A *"
         , "fn f (Int) -> Int;"
         , "fn f x = inc x;"
         ]
      ]

   , named "import a list of names" $ assertAnalyzes
      [ moduleWithInc "A"
      , moduleSource
         [ "module B exports *"
         , "use A { Int, inc }"
         , "fn f (Int) -> Int;"
         , "fn f x = inc x;"
         ]
      ]

   , named "use a function through an alias" $ assertAnalyzes
      [ moduleWithInc "A"
      , moduleSource
         [ "module B exports *"
         , "use A { Int }"
         , "use A as M"
         , "fn f (Int) -> Int;"
         , "fn f x = M.inc x;"
         ]
      ]

   , named "type of the same name from another module is not mixed up" $ assertAnalyzes
      [ moduleWithBox "A"
      , moduleWithBox "B"
      , moduleSource
         [ "module C exports *"
         , "use B { Box, openBox }"
         , "fn f (Box) -> Box;"
         , "fn f b = openBox b;"
         ]
      ]

   , named "types of the same name from two modules are different types" $ assertRejected isTypeError
      [ moduleWithBox "A"
      , moduleWithBox "B"
      , moduleSource
         [ "module C exports *"
         , "use A { Box }"
         , "use B { openBox }"
         , "fn f (Box) -> Box;"
         , "fn f b = openBox b;"
         ]
      ]

   , named "module importing itself" $ assertRejected isSelfImport
      [ moduleSource
         [ "module A exports *"
         , "use A *"
         , "@Pod extern type Int;"
         ]
      ]

   , named "importing a module that does not exist" $ assertRejected isMissingModule
      [ moduleSource
         [ "module A exports *"
         , "use Nope *"
         , "@Pod extern type Int;"
         ]
      ]

   , named "modules importing each other" $ assertRejected isCyclicImport
      [ moduleSource ["module A exports *", "use B *", "extern type X;"]
      , moduleSource ["module B exports *", "use A *", "extern type Y;"]
      ]

   , named "importing a name the module does not have" $ assertRejected isMissingImports
      [ moduleWithInc "A"
      , moduleSource ["module B exports *", "use A { Nope }", "extern type Z;"]
      ]

   , named "importing a name the module does not export" $ assertRejected isPrivateImports
      [ moduleSource
         [ "module A exports { Int }"
         , "@Pod extern type Int;"
         , "extern type Hidden;"
         ]
      , moduleSource ["module B exports *", "use A { Hidden }", "extern type Z;"]
      ]

   , named "exporting a name that is not declared" $ assertRejected isInvalidExport
      [ moduleSource
         [ "module A exports { nope }"
         , "@Pod extern type Int;"
         ]
      ]

   , named "abstract type used through its functions" $ assertAnalyzes
      [ moduleWithPlayer "Int, Player, spawn"
      , moduleSource ["module B exports *", "use A *", "fn f (Int) -> Player;", "fn f n = spawn n;"]
      ]

   , named "constructing an abstract type" $ assertRejected isUndefinedCon
      [ moduleWithPlayer "Int, Player, spawn"
      , moduleSource ["module B exports *", "use A *", "fn f (Int) -> Player;", "fn f n = Player { name = n, hp = n };"]
      ]

   , named "reading a field that is not exported" $ assertRejected isHiddenField
      [ moduleWithPlayer "Int, Player(Player, name), spawn"
      , moduleSource ["module B exports *", "use A *", "fn f (Player) -> Int;", "fn f p = p.hp;"]
      ]

   , named "reading an exported field" $ assertAnalyzes
      [ moduleWithPlayer "Int, Player(Player, name), spawn"
      , moduleSource ["module B exports *", "use A *", "fn f (Player) -> Int;", "fn f p = p.name;"]
      ]

   , named "reading a positional field of an abstract type" $ assertRejected isHiddenPositionalField
      [ modulePair "Int, Pair"
      , moduleSource ["module B exports *", "use A *", "fn f (Pair) -> Int;", "fn f p = p.0;"]
      ]

   , named "reading a positional field of a type with its constructor exported" $ assertAnalyzes
      [ modulePair "Int, Pair(..)"
      , moduleSource ["module B exports *", "use A *", "fn f (Pair) -> Int;", "fn f p = p.1;"]
      ]

   , named "exporting every constructor and field" $ assertAnalyzes
      [ moduleWithPlayer "Int, Player(..), spawn"
      , moduleSource ["module B exports *", "use A *", "fn f (Player) -> Player;", "fn f p = p { hp = p.name };"]
      ]

   , named "a re-exported abstract type stays abstract" $ assertRejected isUndefinedCon
      [ moduleWithPlayer "Int, Player, spawn"
      , moduleSource ["module P exports { Int, Player(..) }", "use A *"]
      , moduleSource ["module C exports *", "use P *", "fn f (Int) -> Player;", "fn f n = Player { name = n, hp = n };"]
      ]

   , named "exporting a constructor without its type" $ assertRejected isExportedCtorAlone
      [ moduleSource ["module A exports { Shape, Circle }", "type Shape = Circle | Square;"] ]

   , named "exporting a constructor the type does not have" $ assertRejected isInvalidExportMembers
      [ moduleSource ["module A exports { Shape(Triangle) }", "type Shape = Circle | Square;"] ]

   , named "the same name imported from two modules" $ assertRejected isAmbiguousImport
      [ moduleWithInc "A"
      , moduleWithInc "A2"
      , moduleSource
         [ "module B exports *"
         , "use A *"
         , "use A2 *"
         , "fn f (Int) -> Int;"
         , "fn f x = inc x;"
         ]
      ]

   , named "an import clashing with a declaration" $ assertRejected isImportDeclConflict
      [ moduleWithInc "A"
      , moduleSource
         [ "module B exports *"
         , "use A *"
         , "@Pod extern type Int;"
         ]
      ]

   , named "using an alias that was never declared" $ assertRejected isUndefinedAlias
      [ moduleWithInc "A"
      , moduleSource
         [ "module B exports *"
         , "use A { Int }"
         , "use A as M"
         , "fn f (Int) -> Int;"
         , "fn f x = N.inc x;"
         ]
      ]

   , named "one alias for two modules" $ assertRejected isAmbiguousAlias
      [ moduleWithInc "A"
      , moduleWithInc "A2"
      , moduleSource
         [ "module B exports *"
         , "use A { Int }"
         , "use A as M"
         , "use A2 as M"
         , "fn f (Int) -> Int;"
         , "fn f x = M.inc x;"
         ]
      ]
   ]

reexportTests :: Test
reexportTests = TestList
   [ named "re-exported function" $ assertAnalyzes
      [ moduleWithInc "A"
      , moduleSource
         [ "module P exports { Int, inc }"
         , "use A *"
         ]
      , moduleSource
         [ "module C exports *"
         , "use P *"
         , "fn f (Int) -> Int;"
         , "fn f x = inc x;"
         ]
      ]

   , named "re-exported type is the type of its declaring module" $ assertAnalyzes
      [ moduleWithBox "A"
      , moduleSource
         [ "module P exports { Box }"
         , "use A { Box }"
         ]
      , moduleSource
         [ "module C exports *"
         , "use P { Box }"
         , "use A { openBox }"
         , "fn f (Box) -> Box;"
         , "fn f b = openBox b;"
         ]
      ]

   , named "one symbol imported through two modules is not ambiguous" $ assertAnalyzes
      [ moduleWithBox "A"
      , moduleSource
         [ "module P exports { Box }"
         , "use A { Box }"
         ]
      , moduleSource
         [ "module C exports *"
         , "use P *"
         , "use A *"
         , "fn f (Box) -> Box;"
         , "fn f b = openBox b;"
         ]
      ]

   , named "re-exported constructors" $ assertAnalyzes
      [ moduleSource
         [ "module A exports *"
         , "type Shape = Circle | Square;"
         ]
      , moduleSource
         [ "module P exports { Shape(..) }"
         , "use A *"
         ]
      , moduleSource
         [ "module C exports *"
         , "use P *"
         , "fn f (Shape) -> Shape;"
         , "fn f Circle = Square;"
         , "fn f Square = Circle;"
         ]
      ]

   , named "chain of re-exports, listed before the modules they come from" $ assertAnalyzes
      [ moduleSource
         [ "module C exports *"
         , "use Q *"
         , "fn f (Int) -> Int;"
         , "fn f x = inc x;"
         ]
      , moduleSource
         [ "module Q exports { Int, inc }"
         , "use P *"
         ]
      , moduleSource
         [ "module P exports { Int, inc }"
         , "use A *"
         ]
      , moduleWithInc "A"
      ]

   , named "re-exported function through a module alias" $ assertAnalyzes
      [ moduleWithInc "A"
      , moduleSource
         [ "module P exports { Int, inc }"
         , "use A *"
         ]
      , moduleSource
         [ "module C exports *"
         , "use P { Int }"
         , "use P as M"
         , "fn f (Int) -> Int;"
         , "fn f x = M.inc x;"
         ]
      ]

   , named "exports * does not re-export imports" $ assertRejected isMissingImports
      [ moduleWithInc "A"
      , moduleSource
         [ "module P exports *"
         , "use A *"
         , "extern type Z;"
         ]
      , moduleSource
         [ "module C exports *"
         , "use P { inc }"
         , "extern type Y;"
         ]
      ]

   , named "re-exporting a name that is not imported" $ assertRejected isInvalidExport
      [ moduleWithInc "A"
      , moduleSource
         [ "module P exports { inc }"
         , "extern type Z;"
         ]
      ]
   ]

nameResolutionTests :: Test
nameResolutionTests = TestList
   [ named "undefined variable" $ assertRejected isUndefinedVar $ inModule
      [ "fn f () -> Int;"
      , "fn f = y;"
      ]

   , named "undefined constructor" $ assertRejected isUndefinedCon $ inModule
      [ "fn f () -> Bool;"
      , "fn f = Nope;"
      ]

   , named "undefined type" $ assertRejected isUndefinedType $ inModule
      [ "fn f () -> Nope;"
      , "fn f = 1;"
      ]

   , named "the same name bound twice in one let" $ assertRejected isDuplicateBinding $ inModule
      [ "fn f (Int) -> Int;"
      , "fn f x = let y = 1, let y = 2 in y;"
      ]

   , named "a let binding shadowing a parameter" $ assertRejected isShadowedBinding $ inModule
      [ "fn f (Int) -> Int;"
      , "fn f x = let x = 1 in x;"
      ]
   ]

typeCheckingTests :: Test
typeCheckingTests = TestList
   [ named "body of the wrong type" $ assertRejected isTypeError $ inModule
      [ "fn f () -> Bool;"
      , "fn f = 1;"
      ]

   , named "constructor result of the wrong type" $ assertRejected isTypeError $ inModule
      [ "fn f () -> Int;"
      , "fn f = True;"
      ]

   , named "argument of the wrong type" $ assertRejected isTypeError $ inModule
      [ "fn f (Int) -> Int;"
      , "fn f x = x;"
      , "fn g () -> Int;"
      , "fn g = f True;"
      ]

   , named "if condition that is not a Bool" $ assertRejected isTypeError $ inModule
      [ "fn f () -> Int;"
      , "fn f = if 1 then 1 else 2;"
      ]

   , named "if branches of different types" $ assertRejected isThenElseTypeMismatch $ inModule
      [ "fn f (Bool) -> Int;"
      , "fn f b = if b then 1 else True;"
      ]

   , named "list elements of different types" $ assertRejected isListElementTypeMismatch $ inModule
      [ "fn f () -> Int;"
      , "fn f = match [1, True] with _ -> 1;"
      ]

   , named "applying something that is not a function" $ assertRejected isNotAFunction $ inModule
      [ "fn f () -> Int;"
      , "fn f = 1 2;"
      ]

   , named "a function without parameters is a function until it is called" $ assertRejected isTypeError $ inModule
      [ "fn g () -> Int;"
      , "fn g = 1;"
      , "fn f () -> Int;"
      , "fn f = g;"
      ]

   , named "a function without parameters is called with () only" $ assertRejected isTooManyArgs $ inModule
      [ "fn g () -> Int;"
      , "fn g = 1;"
      , "fn f () -> Int;"
      , "fn f = g 1;"
      ]

   , named "too many arguments" $ assertRejected isNotAFunction $ inModule
      [ "fn f (Int) -> Int;"
      , "fn f x = x;"
      , "fn g () -> Int;"
      , "fn g = f 1 2;"
      ]

   , named "integer literal out of range" $ assertRejected isIntegerOutOfBounds $ inModule
      [ "fn f () -> Int;"
      , "fn f = 99999999999;"
      ]

   , named "a term whose type would be infinite" $ assertRejected isInfiniteType $ inModule
      [ "fn f () -> Int;"
      , "fn f = let g = .\\x -> x x in 1;"
      ]

   , named "more parameters than the signature has" $ assertRejected isFnArityMismatch $ inModule
      [ "fn f (Int) -> Int;"
      , "fn f x y = x;"
      ]

   , named "fewer parameters than the signature has" $ assertRejected isFnArityMismatch $ inModule
      [ "fn f (Int, Int) -> Int;"
      , "fn f x = x;"
      ]

   , named "constructor pattern with the wrong number of arguments" $ assertRejected isCtorArityMismatch $ inModule
      [ "type P = P Int Int;"
      , "fn f (P) -> Int;"
      , "fn f (P a) = a;"
      ]

   , named "field that does not exist" $ assertRejected isUnknownField $ inModule
      [ "type P = P { x : Int };"
      , "fn f (P) -> Int;"
      , "fn f p = p.y;"
      ]

   , named "field that does not exist in a record construction" $ assertRejected isUnknownField $ inModule
      [ "type P = P { x : Int };"
      , "fn f () -> P;"
      , "fn f = P { z = 1 };"
      ]

   , named "record construction without a field" $ assertRejected isMissingFields $ inModule
      [ "type P = P { x : Int, y : Int };"
      , "fn f () -> P;"
      , "fn f = P { x = 1 };"
      ]

   , named "record construction with a field given twice" $ assertRejected isDuplicateField $ inModule
      [ "type P = P { x : Int, y : Int };"
      , "fn f () -> P;"
      , "fn f = P { x = 1, y = 2, x = 3 };"
      ]

   , named "record update with a field given twice" $ assertRejected isDuplicateField $ inModule
      [ "type P = P { x : Int, y : Int };"
      , "fn f (P) -> P;"
      , "fn f p = p { x = 1, x = 2 };"
      ]

   , named "record construction with the fields in another order" $ assertAnalyzes $ inModule
      [ "type P = P { x : Int, y : Int };"
      , "fn f () -> P;"
      , "fn f = P { y = 2, x = 1 };"
      ]

   , named "record update of one field" $ assertAnalyzes $ inModule
      [ "@Pod type P = P { x : Int, y : Int };"
      , "fn f (P) -> P;"
      , "fn f p = p { x = 1 };"
      ]

   , named "field access on a type that is not a record" $ assertRejected isNotARecordType $ inModule
      [ "fn f (Int) -> Int;"
      , "fn f p = p.x;"
      ]

   , named "tuple index out of range" $ assertRejected isInvalidTupleIndex $ inModule
      [ "fn f () -> Int;"
      , "fn f = (1, 2).5;"
      ]

   , named "positional field of a type with one constructor" $ assertAnalyzes $ inModule
      [ "@Pod type Pair = Pair Int Int;"
      , "fn f (Pair) -> Int;"
      , "fn f p = p.1;"
      ]

   , named "positional field of a generic type" $ assertAnalyzes $ inModule
      [ "type Box a = Box a;"
      , "fn f (Box Int) -> Int;"
      , "fn f b = b.0;"
      ]

   , named "positional field out of range" $ assertRejected isInvalidTupleIndex $ inModule
      [ "@Pod type Pair = Pair Int Int;"
      , "fn f (Pair) -> Int;"
      , "fn f p = p.2;"
      ]

   , named "positional access to a record" $ assertRejected isNotATupleType $ inModule
      [ "@Pod type Pos = Pos { x : Int, y : Int };"
      , "fn f (Pos) -> Int;"
      , "fn f p = p.0;"
      ]

   , named "positional access to a type with several constructors" $ assertRejected isNotATupleType $ inModule
      [ "type Slot = Full Int | Empty;"
      , "fn f (Slot) -> Int;"
      , "fn f s = s.0;"
      ]

   , named "positional access to a type whose constructor is named like it, among others" $ assertRejected isAmbiguousFieldAccess $ inModule
      [ "type Slot = Slot Int | Empty;"
      , "fn f (Slot) -> Int;"
      , "fn f s = s.0;"
      ]
   ]

exhaustivenessTests :: Test
exhaustivenessTests = TestList
   [ named "match covering every constructor" $ assertAnalyzes $ inModule
      [ "fn f (Bool) -> Int;"
      , "fn f b = match b with True -> 1, False -> 0;"
      ]

   , named "match missing a constructor" $ assertRejected isNonExhaustiveMatch $ inModule
      [ "fn f (Bool) -> Int;"
      , "fn f b = match b with True -> 1;"
      ]

   , named "clauses missing a nested constructor" $ assertRejected isNonExhaustiveMatch $ inModule
      [ "type Shape = Square | Circle;"
      , "type Slot = Full Shape | Empty;"
      , "fn f (Slot) -> Int;"
      , "fn f (Full Square) = 1;"
      , "fn f Empty = 2;"
      ]

   , named "clauses covering each column but not every combination" $ assertRejected isNonExhaustiveMatch $ inModule
      [ "fn f (Bool, Bool) -> Int;"
      , "fn f True False = 1;"
      , "fn f False True = 2;"
      ]

   , named "match on literals without a wildcard" $ assertRejected isNonExhaustiveMatch $ inModule
      [ "fn f (Int) -> Int;"
      , "fn f n = match n with 1 -> 10, 2 -> 20;"
      ]

   , named "many columns with a catch-all clause are checked quickly" $
      assertAnalyzesWithin 10 $ inModule $ diagonalClauses 30

   , named "clauses covering nested constructors" $ assertAnalyzes $ inModule
      [ "type Shape = Square | Circle;"
      , "type Slot = Full Shape | Empty;"
      , "fn f (Slot, Bool) -> Int;"
      , "fn f (Full Square) _ = 1;"
      , "fn f (Full _) True = 2;"
      , "fn f _ _ = 3;"
      ]

   , named "partial match on a @NonExhaustive type" $ assertRejected isNonExhaustiveMatch $ inModule
      [ "@NonExhaustive type Key = Up | Down;"
      , "fn f (Key) -> Int;"
      , "fn f k = match k with Up -> 1;"
      ]

   , named "every constructor of a @NonExhaustive type without a wildcard" $ assertRejected isNonExhaustiveMatch $ inModule
      [ "@NonExhaustive type Key = Up | Down;"
      , "fn f (Key) -> Int;"
      , "fn f k = match k with Up -> 1, Down -> 2;"
      ]

   , named "a @NonExhaustive type with a wildcard" $ assertAnalyzes $ inModule
      [ "@NonExhaustive type Key = Up | Down;"
      , "fn f (Key) -> Int;"
      , "fn f k = match k with Up -> 1, _ -> 2;"
      ]

   , named "nested @NonExhaustive type without a wildcard" $ assertRejected isNonExhaustiveMatch $ inModule
      [ "@NonExhaustive type Key = Up | Down;"
      , "type Press = Press Key;"
      , "fn f (Press) -> Int;"
      , "fn f (Press Up) = 1;"
      , "fn f (Press Down) = 2;"
      ]

   , named "let with a tuple pattern" $ assertAnalyzes $ inModule
      [ "fn f () -> Int;"
      , "fn f = let (a, _) = (1, 2) in a;"
      ]

   , named "let with the only constructor of a type" $ assertAnalyzes $ inModule
      [ "@Pod type Wrap = Wrap Int;"
      , "fn f (Wrap) -> Int;"
      , "fn f w = let (Wrap n) = w in n;"
      ]

   , named "let with one of several constructors" $ assertRejected isDoubtfulPattern $ inModule
      [ "type Slot = Full Int | Empty;"
      , "fn f (Slot) -> Int;"
      , "fn f s = let (Full n) = s in n;"
      ]

   , named "let with a doubtful pattern inside a tuple" $ assertRejected isDoubtfulPattern $ inModule
      [ "fn f (Bool) -> Int;"
      , "fn f b = let (True, n) = (b, 1) in n;"
      ]

   , named "let with a list pattern" $ assertRejected isDoubtfulPattern $ inModule
      [ "extern type List a;"
      , "fn f () -> Int;"
      , "fn f = let [a, b] = [1, 2] in a;"
      ]

   , named "let with a literal pattern" $ assertRejected isDoubtfulPattern $ inModule
      [ "fn f (Int) -> Int;"
      , "fn f n = let 5 = n in 1;"
      ]

   , named "later let with a doubtful pattern" $ assertRejected isDoubtfulPattern $ inModule
      [ "fn f (Bool) -> Int;"
      , "fn f b = let a = 1, let False = b in a;"
      ]

   , named "let with the only constructor of a @NonExhaustive type" $ assertRejected isDoubtfulPattern $ inModule
      [ "@NonExhaustive type Wrap = Wrap Int;"
      , "fn f (Wrap) -> Int;"
      , "fn f w = let (Wrap n) = w in n;"
      ]

   , named "lambda parameter with one of several constructors" $ assertRejected isDoubtfulPattern $ inModule
      [ "type Slot = Full Int | Empty;"
      , "fn f (Slot) -> Int;"
      , "fn f s = (.\\(Full n) -> n) s;"
      ]

   , named "second lambda parameter with a literal" $ assertRejected isDoubtfulPattern $ inModule
      [ "fn f () -> Int;"
      , "fn f = (.\\x 5 -> x) 1 2;"
      ]
   ]

-- | For each parameter a clause that wants @True@ there, then a catch-all.
--   Splitting covered columns by constructor takes time exponential in the width.
diagonalClauses
   :: Int     -- ^ the number of parameters
   -> [Text]
diagonalClauses width =
   let parameterTypes = T.intercalate ", " (replicate width "Bool")
       signature = "fn f (" <> parameterTypes <> ") -> Int;"
       diagonal = map (diagonalClause width) [0 .. width - 1]
       catchAll = clauseOf (replicate width "_")
   in signature : diagonal ++ [catchAll]

diagonalClause
   :: Int   -- ^ the number of parameters
   -> Int   -- ^ the parameter that wants @True@
   -> Text
diagonalClause width column =
   let patternAt position = if position == column then "True" else "_"
   in clauseOf (map patternAt [0 .. width - 1])

clauseOf :: [Text] -> Text
clauseOf patterns = "fn f " <> T.unwords patterns <> " = 1;"

integerBoundsTests :: Test
integerBoundsTests = TestList
   -- the prelude has no `opNeg`, so a negative literal must not need it
   [ named "a negative literal" $ assertAnalyzes $ inModule
      [ "fn f () -> Int;", "fn f = -1;" ]

   , named "the lowest value of a type" $ assertAnalyzes $ inModule
      [ "extern type Byte;", "fn f () -> Byte;", "fn f = -128b;" ]

   , named "the lowest Long" $ assertAnalyzes $ inModule
      [ "extern type Long;", "fn f () -> Long;", "fn f = -9223372036854775808l;" ]

   , named "one below the lowest value" $ assertRejected isIntegerOutOfBounds $ inModule
      [ "extern type Byte;", "fn f () -> Byte;", "fn f = -129b;" ]

   , named "the negated lowest value" $ assertRejected isIntegerOutOfBounds $ inModule
      [ "extern type Byte;", "fn f () -> Byte;", "fn f = -(-128b);" ]

   , named "a negative unsigned literal" $ assertRejected isIntegerOutOfBounds $ inModule
      [ "extern type UInt;", "fn f () -> UInt;", "fn f = -5u;" ]

   , named "negative number patterns" $ assertAnalyzes $ inModule
      [ "fn f (Int) -> Int;"
      , "fn f -1 = 1;"
      , "fn f x = match x with -2147483648 -> 2, _ -> 3;"
      ]

   , named "a clause pattern out of range" $ assertRejected isIntegerOutOfBounds $ inModule
      [ "extern type UByte;", "fn f (UByte) -> Int;", "fn f 300ub = 1;", "fn f _ = 0;" ]

   , named "a negative unsigned pattern" $ assertRejected isIntegerOutOfBounds $ inModule
      [ "extern type UInt;", "fn f (UInt) -> Int;", "fn f -5u = 1;", "fn f _ = 0;" ]

   , named "a match pattern out of range" $ assertRejected isIntegerOutOfBounds $ inModule
      [ "fn f (Int) -> Int;", "fn f x = match x with 2147483648 -> 1, _ -> 0;" ]

   , named "a nested pattern out of range" $ assertRejected isIntegerOutOfBounds $ inModule
      [ "extern type Byte;"
      , "type Wrap = Wrap Byte;"
      , "fn f (Wrap) -> Int;"
      , "fn f (Wrap -129b) = 1;"
      , "fn f _ = 0;"
      ]

   , named "a let pattern out of range" $ assertRejected isIntegerOutOfBounds $ inModule
      [ "fn f (Int) -> Int;", "fn f x = let 2147483648 = x in 1;" ]

   , named "a lambda pattern out of range" $ assertRejected isIntegerOutOfBounds $ inModule
      [ "fn f () -> Int;", "fn f = (.\\2147483648 -> 1) 1;" ]

   , named "negative and positive patterns differ" $ assertUnreachable 0
      [ "fn f (Int) -> Int;", "fn f -1 = 1;", "fn f 1 = 2;", "fn f _ = 0;" ]

   , named "a repeated negative pattern" $ assertUnreachable 1
      [ "fn f (Int) -> Int;", "fn f -1 = 1;", "fn f -1 = 2;", "fn f _ = 0;" ]
   ]

parameterModeTests :: Test
parameterModeTests = TestList
   [ named "a write hands back its `*` parameter" $ assertAnalyzes $ inModule
      [ "extern type V;", "fn push (Int, *V) -> *V;", "fn push x v = v;" ]

   , named "a result handed back with another value" $ assertAnalyzes $ inModule
      [ "extern type Console;", "extern fn readInt (*Console) -> (Int, *Console);" ]

   , named "`*` result without a `*` parameter" $ assertRejected isHandedBackWithoutTake $ inModule
      [ "extern type V;", "fn f (V) -> *V;", "fn f v = v;" ]

   , named "one `*` parameter handed back twice" $ assertRejected isHandedBackWithoutTake $ inModule
      [ "extern type A;", "extern fn bad (*A) -> (*A, *A);" ]

   , named "`*` result without a `*` parameter in a callback type" $ assertRejected isHandedBackWithoutTake $ inModule
      [ "extern fn bad (fn(a) -> *a) -> ();" ]

   , named "a taking function where one is expected" $ assertAnalyzes $ inModule
      [ "extern type V;"
      , "extern fn apply (fn(*V) -> *V, *V) -> *V;"
      , "fn taker (*V) -> *V;", "fn taker v = v;"
      , "fn g (*V) -> *V;", "fn g v = apply taker v;"
      ]

   , named "a reading function where a taking one is expected" $ assertRejected isTypeError $ inModule
      [ "extern type V;"
      , "extern fn apply (fn(*V) -> *V, *V) -> *V;"
      , "fn reader (V) -> V;", "fn reader v = v;"
      , "fn g (*V) -> *V;", "fn g v = apply reader v;"
      ]
   ]

copyabilityTests :: Test
copyabilityTests = TestList
   [ named "@Pod product of @Pod fields" $ assertAnalyzes $ inModule
      [ "@Pod extern type F;", "@Pod type V = V F F;" ]

   , named "@Pod enum" $ assertAnalyzes $ inModule
      [ "@Pod type Dir = Up | Down;" ]

   , named "@Pod with a field that is not @Pod" $ assertRejected isInvalidPod $ inModule
      [ "extern type H;", "@Pod type V = V H;" ]

   , named "generic @Pod" $ assertRejected isInvalidPod $ inModule
      [ "@Pod type B a = B a;" ]

   , named "@Pod with several constructors and fields" $ assertRejected isInvalidPod $ inModule
      [ "@Pod extern type F;", "@Pod type S = A F | B;" ]

   , named "@Pod with a field that has no data" $ assertRejected isInvalidPod $ inModule
      [ "@Pod type M = M;", "@Pod type V = V M;" ]

   , named "@Copyable over a type parameter" $ assertAnalyzes $ inModule
      [ "@Copyable type Box a = Box a;" ]

   , named "@Copyable with a field that is not copyable" $ assertRejected isNotCopyableField $ inModule
      [ "extern type H;", "@Copyable type W = W H;" ]

   , named "@Copyable with a type argument that is not copyable" $ assertRejected isNotCopyableField $ inModule
      [ "extern type H;", "@Copyable type Box a = Box a;", "@Copyable type W = W (Box H);" ]

   , named "@Pod with @Drop" $ assertRejected isPodWithDrop $ inModule
      [ "extern fn freeH (*H) -> ();", "@Pod @Drop(freeH) extern type H;" ]

   , named "plain @Copyable with @Drop" $ assertRejected isCopyableWithDrop $ inModule
      [ "type B = B;", "fn freeW (*W) -> ();", "fn freeW w = ();", "@Copyable @Drop(freeW) type W = W B;" ]

   , named "plain @Copyable on an extern type" $ assertRejected isCopyableExtern $ inModule
      [ "@Copyable extern type H;" ]

   , named "extern type with copy and drop functions" $ assertAnalyzes $ inModule
      [ "extern fn copyH (H) -> H;", "extern fn freeH (*H) -> ();", "@Drop(freeH) @Copyable(copyH) extern type H;" ]

   , named "copy function with the wrong signature" $ assertRejected isCopyFunctionSignature $ inModule
      [ "extern fn copyH (H) -> Int;", "@Copyable(copyH) extern type H;" ]

   , named "drop function that reads instead of taking" $ assertRejected isDropFunctionSignature $ inModule
      [ "extern fn freeH (H) -> ();", "@Drop(freeH) extern type H;" ]

   , named "unknown drop function" $ assertRejected isUnknownOwnershipFunction $ inModule
      [ "@Drop(nope) extern type H;" ]
   ]

uniqueVariantTests :: Test
uniqueVariantTests = TestList
   [ named "a function and its unique variant" $ assertAnalyzes $ inModule
      [ "fn inc (Int) -> Int;"
      , "fn inc x = x;"
      , "fn inc' (Int) -> Int;"
      , "fn inc' x = inc x;"
      , "fn twice (Int) -> Int;"
      , "fn twice x = inc' (inc' x);"
      ]

   , named "`'` at the end is in place" $
      assertBool "map' warned" (not (hasMisplacedPrime (Ident "map'")))

   , named "`'` inside a name is misplaced" $
      assertBool "map'wrong not warned" (hasMisplacedPrime (Ident "map'wrong"))

   , named "two `'` are misplaced" $
      assertBool "map'' not warned" (hasMisplacedPrime (Ident "map''"))
   ]

systemTests :: Test
systemTests = TestList
   [ named "system with a definition and an implementation" $ assertAnalyzes $ inModule
      [ "type Pos = Pos Int;"
      , "system Move #(Pos) -> ();"
      , "system Move p = ();"
      ]

   , named "system definition without an implementation" $ assertRejected isMissingSystemImpls $ inModule
      [ "type Pos = Pos Int;"
      , "system Move #(Pos) -> ();"
      ]

   , named "system implementation without a definition" $ assertRejected isMissingSystemDef $ inModule
      [ "type Pos = Pos Int;"
      , "system Move p = ();"
      ]

   , named "system defined twice" $ assertRejected isSystemRedeclaration $ inModule
      [ "type Pos = Pos Int;"
      , "system Move #(Pos) -> ();"
      , "system Move #(Pos) -> ();"
      , "system Move p = ();"
      ]

   , named "system implementation with the wrong number of entities" $ assertRejected isSystemArityMismatch $ inModule
      [ "type Pos = Pos Int;"
      , "type Vel = Vel Int;"
      , "system Move #(Pos, Vel) -> ();"
      , "system Move p = ();"
      ]
   ]

-- | The types the system tests query: components, a tag and resources.
ecsTypes :: [Text]
ecsTypes =
   [ "type Pos = Pos Int;"
   , "type Vel = Vel Int;"
   , "type Marker = Marker;"
   , "@Tag type Enemy = Enemy;"
   , "@Resource type Console = Console;"
   , "@Resource type Gravity = Gravity Int;"
   ]

bundleTests :: Test
bundleTests = TestList
   [ named "a component and a tag are spawned" $ assertAnalyzes $ inModuleWithEcs $ ecsTypes ++
      [ "system Make with *Commands -> Commands;"
      , "system Make with commands = let (after, _) = spawn (Pos 1, Enemy) commands in after;"
      ]

   , named "a generic function spawns a bundle" $ assertAnalyzes $ inModuleWithEcs $ ecsTypes ++
      spawnAtDeclarations ++
      [ "system Make with *Commands -> Commands;"
      , "system Make with commands = spawnAt (Pos 1) commands;"
      ]

   , named "a component is spawned once" $ assertRejected isRepeatedInBundle $ inModuleWithEcs $ ecsTypes ++
      [ "system Make with *Commands -> Commands;"
      , "system Make with commands = let (after, _) = spawn (Pos 1, Pos 2) commands in after;"
      ]

   , named "a resource is not spawned" $ assertRejected isResourceInBundle $ inModuleWithEcs $ ecsTypes ++
      [ "system Make with *Commands -> Commands;"
      , "system Make with commands = let (after, _) = spawn (Gravity 1) commands in after;"
      ]

   , named "a type without data is spawned only as a tag" $ assertRejected isUnmarkedInBundle $ inModuleWithEcs $ ecsTypes ++
      [ "system Make with *Commands -> Commands;"
      , "system Make with commands = let (after, _) = spawn Marker commands in after;"
      ]

   , named "a tuple in a bundle is not a component" $ assertRejected isNotAComponent $ inModuleWithEcs $ ecsTypes ++
      [ "system Make with *Commands -> Commands;"
      , "system Make with commands = let (after, _) = spawn (Pos 1, (Vel 2, Enemy)) commands in after;"
      ]

   , named "the entity of the loop is queried with a component" $ assertAnalyzes $ inModuleWithEcs $ ecsTypes ++
      [ "system Move #(Entity, Pos) -> Pos;"
      , "system Move entity pos = pos;"
      ]

   , named "a group of only the entity matches nothing" $ assertRejected isOnlyEntityInGroup $ inModuleWithEcs $ ecsTypes ++
      [ "system Alone #(Entity) -> ();"
      , "system Alone entity = ();"
      ]

   , named "the entity of the loop is never written" $ assertRejected isWrittenEntity $ inModuleWithEcs $ ecsTypes ++
      [ "system Move #(Entity, Pos) -> (Entity, Pos);"
      , "system Move entity pos = (entity, pos);"
      ]

   , named "the entity of the loop is despawned through the commands" $ assertAnalyzes $ inModuleWithEcs $ ecsTypes ++
      [ "system Kill #(Entity, Pos) with *Commands -> ((), Commands);"
      , "system Kill entity pos with commands = ((), despawn entity commands);"
      ]

   , named "only an entity is despawned" $ assertRejected isTypeError $ inModuleWithEcs $ ecsTypes ++
      [ "system Kill #(Pos) with *Commands -> ((), Commands);"
      , "system Kill pos with commands = ((), despawn pos commands);"
      ]

   , named "a generic function is checked where it is called" $ assertRejected isResourceInBundle $ inModuleWithEcs $ ecsTypes ++
      spawnAtDeclarations ++
      [ "system Make with *Commands -> Commands;"
      , "system Make with commands = spawnAt (Gravity 1) commands;"
      ]
   ]

-- | A function that spawns any bundle.
spawnAtDeclarations :: [Text]
spawnAtDeclarations =
   [ "fn spawnAt (bundle, *Commands) -> *Commands;"
   , "fn spawnAt value commands = let (after, _) = spawn value commands in after;"
   ]

systemSignatureTests :: Test
systemSignatureTests = TestList
   [ named "the commands are taken after with" $ assertAnalyzes $ inModuleWithEcs $ ecsTypes ++
      [ "system Make with *Commands -> Commands;"
      , "system Make with commands = let (after, _) = spawn (Pos 1, Vel 2) commands in after;"
      ]

   , named "an extern type is a resource only when it is marked" $ assertRejected isUnmarkedResource $ inModule $ ecsTypes ++
      [ "extern type Window;"
      , "system Draw with *Window -> Window;"
      , "system Draw with window = window;"
      ]

   , named "written component, tag and written resource" $ assertAnalyzes $ inModule $ ecsTypes ++
      [ "system Move #(Pos, Vel, Enemy) with *Console -> (Pos, Console);"
      , "system Move pos vel enemy with console = (pos, console);"
      ]

   , named "read resource has no slot" $ assertAnalyzes $ inModule $ ecsTypes ++
      [ "system Fall #(Pos) with Gravity -> Pos;"
      , "system Fall pos with gravity = pos;"
      ]

   , named "slot per group, then per written resource" $ assertAnalyzes $ inModule $ ecsTypes ++
      [ "system Move #(Pos, Vel) #(Vel) with *Console, Gravity -> ((Vel, Pos), (), Console);"
      , "system Move pos vel, other with console gravity = ((vel, pos), (), console);"
      ]

   , named "resource queried as a component" $ assertRejected isResourceInQuery $ inModule $ ecsTypes ++
      [ "system Move #(Console) -> ();" ]

   , named "type without data and without a modifier" $ assertRejected isUnmarkedZeroSized $ inModule $ ecsTypes ++
      [ "system Move #(Marker) -> ();" ]

   , named "a type that is not a resource after with" $ assertRejected isUnmarkedResource $ inModule $ ecsTypes ++
      [ "system Move with Pos -> ();" ]

   , named "tag as a resource" $ assertRejected isUnmarkedResource $ inModule $ ecsTypes ++
      [ "system Move with Enemy -> ();" ]

   , named "written resource without its slot" $ assertRejected isResultSlotCount $ inModule $ ecsTypes ++
      [ "system Move #(Pos) with *Console -> Pos;" ]

   , named "slot of a component the group does not query" $ assertRejected isNotInGroup $ inModule $ ecsTypes ++
      [ "system Move #(Pos) -> Vel;" ]

   , named "component written twice" $ assertRejected isWrittenTwice $ inModule $ ecsTypes ++
      [ "system Move #(Pos, Vel) -> (Pos, Pos);" ]

   , named "tag written" $ assertRejected isWrittenMarker $ inModule $ ecsTypes ++
      [ "system Move #(Pos, Enemy) -> (Pos, Enemy);" ]

   , named "slot of a written resource with another type" $ assertRejected isInvalidResourceSlot $ inModule $ ecsTypes ++
      [ "system Move #(Pos) with *Console -> ((), Pos);" ]

   , named "a system creates a resource it does not take" $ assertAnalyzes $ inModule $ ecsTypes ++
      [ "system Setup -> Gravity;"
      , "system Setup = Gravity 1;"
      ]

   , named "created resources come after the slots" $ assertAnalyzes $ inModule $ ecsTypes ++
      [ "system Move #(Pos) with *Console -> (Pos, Console, Gravity);"
      , "system Move pos with console = (pos, console, Gravity 1);"
      ]

   , named "a group slot of several components before a created resource" $ assertAnalyzes $ inModule $ ecsTypes ++
      [ "system Move #(Pos, Vel) -> (Pos, Vel, Gravity);"
      , "system Move pos vel = (pos, vel, Gravity 1);"
      ]

   , named "a read resource is not replaced" $ assertRejected isResultSlotCount $ inModule $ ecsTypes ++
      [ "system Setup with Gravity -> Gravity;" ]

   , named "a type that is not a resource is not created" $ assertRejected isResultSlotCount $ inModule $ ecsTypes ++
      [ "system Setup -> Pos;" ]

   , named "a created resource before a slot" $ assertRejected isInvalidResourceSlot $ inModule $ ecsTypes ++
      [ "system Move with *Console -> (Gravity, Console);" ]

   , named "the slot of a `*` resource may be an Option of it" $ assertAnalyzes $ inModuleWithOption $ ecsTypes ++
      [ "system Clean with *Gravity -> Option Gravity;"
      , "system Clean with gravity = None;"
      ]

   , named "a created resource may be an Option" $ assertAnalyzes $ inModuleWithOption $ ecsTypes ++
      [ "system Setup with *Console -> (Console, Option Gravity);"
      , "system Setup with console = (console, Some (Gravity 1));"
      ]

   , named "an optional slot and an optional created resource" $ assertAnalyzes $ inModuleWithOption $ ecsTypes ++
      [ "system Swap with *Gravity -> (Option Gravity, Option Console);"
      , "system Swap with gravity = (None, None);"
      ]

   , named "an Option of a read resource has no slot" $ assertRejected isResultSlotCount $ inModuleWithOption $ ecsTypes ++
      [ "system Clean with Gravity -> Option Gravity;" ]

   , named "an Option of another resource is not the slot" $ assertRejected isInvalidResourceSlot $ inModuleWithOption $ ecsTypes ++
      [ "system Clean with *Gravity -> (Option Pos);" ]

   , named "a permanent resource is never removed" $ assertRejected isOptionalPermanent $ inModuleWithOption $ ecsTypes ++
      [ "@Resource", "@Permanent", "type Out = Out;"
      , "system Clean with *Out -> Option Out;"
      ]

   , named "a permanent resource is never created by an Option" $ assertRejected isOptionalPermanent $ inModuleWithOption $ ecsTypes ++
      [ "@Resource", "@Permanent", "type Out = Out;"
      , "system Setup -> Option Out;"
      ]

   , named "a system with a group does not remove a resource" $ assertRejected isRemovalWithGroup $ inModuleWithOption $ ecsTypes ++
      [ "system Spend #(Pos) with *Gravity -> (Pos, Option Gravity);"
      , "system Spend pos with gravity = (pos, None);"
      ]

   , named "a system with a group creates an optional resource" $ assertAnalyzes $ inModuleWithOption $ ecsTypes ++
      [ "system Spend #(Pos) -> (Pos, Option Gravity);"
      , "system Spend pos = (pos, Some (Gravity 1));"
      ]

   , named "a system prints through the console of another module" $ assertAnalyzes
      [ consoleModule
      , moduleSource
         [ "module B exports *", "use A *"
         , "system Print with *Console -> Console;"
         , "system Print with console = printInt 1 console;"
         ]
      ]

   , named "a system cannot forge the console of another module" $ assertRejected isUndefinedCon
      [ consoleModule
      , moduleSource
         [ "module B exports *", "use A *"
         , "system Forge with *Console -> Console;"
         , "system Forge with console = Console;"
         ]
      ]
   ]

-- | A module that exports a permanent console without its constructor, as Std.Console does.
consoleModule :: Text
consoleModule = moduleSource
   [ "module A exports { Int, Console, printInt }"
   , "@Pod extern type Int;"
   , "@Resource"
   , "@Permanent"
   , "type Console = Console;"
   , "@Intrinsic"
   , "extern fn printInt (Int, *Console) -> *Console;"
   ]

-- Helpers -------------------------------------------------------------------

-- | Parses the sources and runs the whole semantic analysis on them.
--   A source that does not parse fails the test, since it is a broken test.
-- | Analyzes modules as part of Std, which may use @Intrinsic and @number@.
analyze :: [Text] -> IO (Either [SemError] AnalysisResult)
analyze = analyzeInPackage stdPackageName

analyzeInPackage :: PackageName -> [Text] -> IO (Either [SemError] AnalysisResult)
analyzeInPackage package sources = do
   let parsed = parseProgram "<test>" <$> sources
   unless (null (lefts parsed)) $
      assertFailure $
         "Parsing error occurred during semantic tests:\n"
            <> intercalate "\n" (map show (lefts parsed))
   let programs = rights parsed
   let packages = M.fromList [ (program.moduleDef.name, package) | program <- programs ]
   runExceptT $
      fullAnalysis
         (const (pure ()))
         (const (const (pure ())))
         programs
         packages
         Target64

-- | Outside Std, the analysis rejects the program with an error satisfying the predicate.
assertRejectedOutsideStd :: (SemError -> Bool) -> [Text] -> Assertion
assertRejectedOutsideStd isExpected sources = analyzeInPackage "app" sources >>= \case
   Right _     -> assertFailure "expected an error, but the analysis succeeded"
   Left errors -> unless (any isExpected errors) $
      assertFailure ("none of the errors is the expected one: " <> show errors)

-- | The analysis accepts the program outside Std.
assertAnalyzesOutsideStd :: [Text] -> Assertion
assertAnalyzesOutsideStd sources = analyzeInPackage "app" sources >>= \case
   Left errors -> assertFailure ("unexpected errors: " <> show errors)
   Right _     -> pure ()

-- | The analysis accepts the program.
assertAnalyzes :: [Text] -> Assertion
assertAnalyzes sources = analyze sources >>= \case
   Left errors -> assertFailure ("unexpected errors: " <> show errors)
   Right _     -> pure ()

-- | The analysis accepts the program before the time limit.
assertAnalyzesWithin
   :: Int     -- ^ the limit in seconds
   -> [Text]
   -> Assertion
assertAnalyzesWithin seconds sources = do
   finished <- timeout (seconds * 1000000) (assertAnalyzes sources)
   case finished of
      Just () -> pure ()
      Nothing -> assertFailure ("the analysis took more than " <> show seconds <> " seconds")

-- | The analysis rejects the program with at least one error satisfying the predicate.
--   Errors carry source locations, so tests match on the kind of error.
assertRejected :: (SemError -> Bool) -> [Text] -> Assertion
assertRejected isExpected sources = analyze sources >>= \case
   Right _     -> assertFailure "expected an error, but the analysis succeeded"
   Left errors -> unless (any isExpected errors) $
      assertFailure ("none of the errors is the expected one: " <> show errors)

-- | A test case with a name that shows up when it fails.
named :: String -> Assertion -> Test
named label assertion = TestLabel label (TestCase assertion)

constraintTests :: Test
constraintTests = TestList
   [ named "number operator on an Int" $ assertAnalyzes $ inIntrinsicModule
      [ "fn f (Int) -> Int;"
      , "fn f x = x + 1;"
      ]

   , named "number operator on a Double" $ assertAnalyzes $ inIntrinsicModule
      [ "fn f (Double) -> Double;"
      , "fn f x = x + 1.0;"
      ]

   , named "number comparison" $ assertAnalyzes $ inIntrinsicModule
      [ "fn f (Long) -> Bool;"
      , "fn f x = x == x;"
      ]

   , named "let bound lambda on numbers" $ assertAnalyzes $ inIntrinsicModule
      [ "fn f () -> Int;"
      , "fn f = let double = .\\x -> x + x in double 1;"
      ]

   , named "number in the signature of a function" $ assertAnalyzes $ inIntrinsicModule
      [ "fn twice (number) -> number;"
      , "fn twice x = x + x;"
      , "fn g () -> Int;"
      , "fn g = twice 2;"
      ]

   , named "concatenating strings" $ assertAnalyzes $ inIntrinsicModule
      [ "fn f (String) -> String;"
      , "fn f s = s <> s;"
      ]

   , named "concatenating lists" $ assertAnalyzes $ inIntrinsicModule
      [ "fn f (List Int) -> List Int;"
      , "fn f xs = xs <> [1];"
      ]

   , named "a type named as a number type of Std is not a number" $ assertRejected isUnsatisfiedConstraint $ inIntrinsicModule
      [ "extern type Size;"
      , "fn f (Size) -> Size;"
      , "fn f x = x + x;"
      ]

   , named "a list of another module is not concatenative" $ assertRejected isUnsatisfiedConstraint
      [ moduleSource
         [ "module T exports *"
         , "@Pod extern type Int;"
         , "type List a = Empty | Item a;"
         , "extern fn opConcat (concatenative, concatenative) -> concatenative;"
         , "fn f (List Int) -> List Int;"
         , "fn f xs = xs <> xs;"
         ]
      ]

   , named "number operator on a Bool" $ assertRejected isUnsatisfiedConstraint $ inIntrinsicModule
      [ "fn f (Bool) -> Bool;"
      , "fn f b = b + b;"
      ]

   , named "number operator on a generic" $ assertRejected isUnsatisfiedConstraint $ inIntrinsicModule
      [ "fn f (a) -> a;"
      , "fn f x = x + x;"
      ]

   , named "concatenating numbers" $ assertRejected isUnsatisfiedConstraint $ inIntrinsicModule
      [ "fn f (Int) -> Int;"
      , "fn f x = x <> x;"
      ]

   , named "number lambda checked against a function on Bool" $ assertRejected isUnsatisfiedConstraint $ inIntrinsicModule
      [ "fn f () -> fn(Bool) -> Bool;"
      , "fn f = .\\x -> x + x;"
      ]

   , named "value both a number and concatenative" $ assertRejected isUnsatisfiedConstraint $ inIntrinsicModule
      [ "fn f (Int) -> Int;"
      , "fn f n = let g = .\\x -> (x + x) <> x in n;"
      ]

   , named "number whose type is never fixed" $ assertRejected isAmbiguousConstraint $ inIntrinsicModule
      [ "fn f (Int) -> Int;"
      , "fn f n = let g = .\\x -> x + x in n;"
      ]
   ]

intrinsicDeclarationTests :: Test
intrinsicDeclarationTests = TestList
   [ named "the backend implements every intrinsic" $
      M.keys intrinsicBodies @?= M.keys intrinsicArities

   , named "intrinsic the compiler defines" $ assertAnalyzes $ inModule
      [ "@Intrinsic"
      , "extern fn opSub (Int, Int) -> Int;"
      ]

   , named "intrinsic the compiler does not define" $ assertRejected isUnknownIntrinsic $ inModule
      [ "@Intrinsic"
      , "extern fn opTeleport (Int) -> Int;"
      ]

   , named "intrinsic with the wrong number of parameters" $ assertRejected isIntrinsicArityMismatch $ inModule
      [ "@Intrinsic"
      , "extern fn opNeg (Int, Int) -> Int;"
      ]

   , named "intrinsic outside Std" $ assertRejectedOutsideStd isIntrinsicOutsideStd $ inModule
      [ "@Intrinsic"
      , "extern fn opSub (Int, Int) -> Int;"
      ]

   , named "number in a signature outside Std" $ assertRejectedOutsideStd isIntrinsicTypeOutsideStd $ inModule
      [ "extern fn twice (number) -> number;" ]

   , named "concatenative in a type outside Std" $ assertRejectedOutsideStd isIntrinsicTypeOutsideStd $ inModule
      [ "type Pair = Pair concatenative concatenative;" ]

   , named "bundle in a signature outside Std" $ assertAnalyzesOutsideStd $ inModule
      [ "fn keep (bundle) -> bundle;"
      , "fn keep value = value;"
      ]
   ]

-- | A single module `T` whose operators take any number or concatenative type,
--   as the intrinsic operators of Std do.
inIntrinsicModule :: [Text] -> [Text]
inIntrinsicModule declarations = inModuleWithStdTypes $
   [ "@Intrinsic"
   , "extern fn opAdd (number, number) -> number;"
   , "@Intrinsic"
   , "extern fn opEq (number, number) -> Bool;"
   -- the compiler has no C code for `opConcat` yet, so it is not @Intrinsic here
   , "extern fn opConcat (concatenative, concatenative) -> concatenative;"
   ] ++ declarations

-- | Module `T` with the number types, `String` and `List` from their modules
--   of Std, as `number` and `concatenative` accept only those.
inModuleWithStdTypes :: [Text] -> [Text]
inModuleWithStdTypes declarations =
   let numModule = moduleSource
         [ "module Std.Num exports *"
         , "@Pod extern type Int;"
         , "@Pod extern type UInt;"
         , "extern type Long;"
         , "extern type Double;"
         ]
       stringModule = moduleSource ["module Std.String exports *", "extern type String;"]
       listModule = moduleSource ["module Std.List exports *", "extern type List a;"]
       header =
         [ "module T exports *"
         , "use Std.Num { Int, UInt, Long, Double }"
         , "use Std.String { String }"
         , "use Std.List { List }"
         , "type Bool = True | False;"
         ]
   in [numModule, stringModule, listModule, T.unlines (header ++ declarations)]

-- | The lines every test module starts with: there are no builtin types or
--   operators, so `Int`, `Bool` and the arithmetic functions are declared here.
preludeLines :: [Text]
preludeLines =
   [ "module T exports *"
   , "@Pod extern type Int;"
   , "type Bool = True | False;"
   , "extern fn opAdd(Int, Int) -> Int;"
   , "extern fn opEq(Int, Int) -> Bool;"
   ]

-- | A single module `T`: the prelude followed by the given declarations.
inModule :: [Text] -> [Text]
inModule declarations = [T.unlines (preludeLines ++ declarations)]

-- | Module `T` that uses `Option` of `Std.Option`, as optional result slots need.
inModuleWithOption :: [Text] -> [Text]
inModuleWithOption declarations =
   let optionModule = moduleSource ["module Std.Option exports *", "type Option a = Some a | None;"]
       (header, prelude) = splitAt 1 preludeLines
       imports = ["use Std.Option { Option, Some, None }"]
   in [optionModule, T.unlines (header ++ imports ++ prelude ++ declarations)]

-- | Module `T` that uses `Commands`, `spawn` and `despawn` of `Std.Ecs`, as new and deleted entities need.
inModuleWithEcs :: [Text] -> [Text]
inModuleWithEcs declarations =
   let ecsModule = moduleSource
         [ "module Std.Ecs exports *"
         , "@Resource"
         , "extern type Commands;"
         , "@Pod"
         , "extern type Entity;"
         , "@Intrinsic"
         , "extern fn spawn (bundle, *Commands) -> (*Commands, Entity);"
         , "@Intrinsic"
         , "extern fn despawn (Entity, *Commands) -> *Commands;"
         ]
       (header, prelude) = splitAt 1 preludeLines
       imports = ["use Std.Ecs { Commands, Entity, spawn, despawn }"]
   in [ecsModule, T.unlines (header ++ imports ++ prelude ++ declarations)]

-- | A module with the given header and body lines, for tests with several modules.
moduleSource :: [Text] -> Text
moduleSource = T.unlines

-- | A module that declares `Int` and a type `Pair` with two positional fields, with the given exports.
modulePair :: Text -> Text
modulePair exports = moduleSource
   [ "module A exports { " <> exports <> " }"
   , "@Pod extern type Int;"
   , "@Pod type Pair = Pair Int Int;"
   ]

-- | A module that declares `Int` and a function `inc` on it.
moduleWithInc :: Text -> Text
moduleWithInc moduleName = moduleSource
   [ "module " <> moduleName <> " exports *"
   , "@Pod extern type Int;"
   , "fn inc (Int) -> Int;"
   , "fn inc x = x;"
   ]

-- | A module that declares its own type `Box` and a function `openBox` on it.
-- | A module that declares a record @Player@ and exports the given list.
moduleWithPlayer :: Text -> Text
moduleWithPlayer exportList = moduleSource
   [ "module A exports { " <> exportList <> " }"
   , "@Pod extern type Int;"
   , "@Pod type Player = Player { name : Int, hp : Int };"
   , "fn spawn (Int) -> Player;"
   , "fn spawn n = Player { name = n, hp = n };"
   ]

moduleWithBox :: Text -> Text
moduleWithBox moduleName = moduleSource
   [ "module " <> moduleName <> " exports *"
   , "@Pod type Box = Box;"
   , "fn openBox (Box) -> Box;"
   , "fn openBox b = b;"
   ]

-- Error kinds ---------------------------------------------------------------

isSelfImport, isCyclicImport, isMissingModule, isMissingImports, isPrivateImports :: SemError -> Bool
isSelfImport = \case { SEImportError (SESelfImportError {}) -> True; _ -> False }
isCyclicImport = \case { SEImportError (SECyclicImportError {}) -> True; _ -> False }
isMissingModule = \case { SEImportError (SEMissingModule {}) -> True; _ -> False }
isMissingImports = \case { SEImportError (SEMissingImports {}) -> True; _ -> False }
isPrivateImports = \case { SEImportError (SEPrivateImports {}) -> True; _ -> False }

isDropFunctionSignature :: SemError -> Bool
isDropFunctionSignature = \case { SEModifierError (SEDropFunctionSignature {}) -> True; _ -> False }

isHandedBackWithoutTake :: SemError -> Bool
isHandedBackWithoutTake = \case { SEDefinitionError (SEHandedBackWithoutTake {}) -> True; _ -> False }

isInvalidPod, isNotCopyableField, isPodWithDrop, isCopyableWithDrop, isCopyableExtern, isCopyFunctionSignature, isUnknownOwnershipFunction :: SemError -> Bool
isInvalidPod = \case { SEModifierError (SEInvalidPod {}) -> True; _ -> False }
isNotCopyableField = \case { SEModifierError (SENotCopyableField {}) -> True; _ -> False }
isPodWithDrop = \case { SEModifierError (SEPodWithDrop {}) -> True; _ -> False }
isCopyableWithDrop = \case { SEModifierError (SECopyableWithDrop {}) -> True; _ -> False }
isCopyableExtern = \case { SEModifierError (SECopyableExtern {}) -> True; _ -> False }
isCopyFunctionSignature = \case { SEModifierError (SECopyFunctionSignature {}) -> True; _ -> False }
isUnknownOwnershipFunction = \case { SEModifierError (SEUnknownOwnershipFunction {}) -> True; _ -> False }

isMissingFields, isDuplicateField :: SemError -> Bool
isMissingFields = \case { SETypeCheckError (SEMissingFields {}) -> True; _ -> False }
isDuplicateField = \case { SETypeCheckError (SEDuplicateField {}) -> True; _ -> False }

isNotATupleType, isAmbiguousFieldAccess :: SemError -> Bool
isNotATupleType = \case { SETypeCheckError (SENotATupleType {}) -> True; _ -> False }
isAmbiguousFieldAccess = \case { SETypeCheckError (SEAmbiguousFieldAccess {}) -> True; _ -> False }

isHiddenPositionalField :: SemError -> Bool
isHiddenPositionalField = \case { SETypeCheckError (SEHiddenPositionalField {}) -> True; _ -> False }

isExportedCtorAlone, isInvalidExportMembers, isHiddenField :: SemError -> Bool
isExportedCtorAlone = \case { SEImportError (SEExportedCtorAlone {}) -> True; _ -> False }
isInvalidExportMembers = \case { SEImportError (SEInvalidExportMembers {}) -> True; _ -> False }
isHiddenField = \case { SETypeCheckError (SEHiddenField {}) -> True; _ -> False }

isInvalidExport, isAmbiguousAlias, isAmbiguousImport, isImportDeclConflict :: SemError -> Bool
isInvalidExport = \case { SEImportError (SEInvalidExport {}) -> True; _ -> False }
isAmbiguousAlias = \case { SEImportError (SEAmbiguousAlias {}) -> True; _ -> False }
isAmbiguousImport = \case { SEImportError (SEAmbiguousImport {}) -> True; _ -> False }
isImportDeclConflict = \case { SEImportError (SEImportDeclConflict {}) -> True; _ -> False }

isTypeRedeclaration, isFnRedeclaration, isExternFnRedeclaration, isExternTypeRedeclaration :: SemError -> Bool
isTypeRedeclaration = \case { SERedeclarationError (SETypeRedeclaration {}) -> True; _ -> False }
isFnRedeclaration = \case { SERedeclarationError (SEFnRedeclaration {}) -> True; _ -> False }
isExternFnRedeclaration = \case { SERedeclarationError (SEExternFnRedeclaration {}) -> True; _ -> False }
isExternTypeRedeclaration = \case { SERedeclarationError (SEExternTypeRedeclaration {}) -> True; _ -> False }

isPermanentNotResource, isPermanentWithData :: SemError -> Bool
isPermanentNotResource = \case { SEModifierError (SEPermanentNotResource {}) -> True; _ -> False }
isPermanentWithData = \case { SEModifierError (SEPermanentWithData {}) -> True; _ -> False }

isInvalidTagType :: SemError -> Bool
isInvalidTagType = \case { SEModifierError (SEInvalidTagType {}) -> True; _ -> False }

isSystemRedeclaration, isCtorRedeclaration, isDuplicateBinding, isShadowedBinding :: SemError -> Bool
isSystemRedeclaration = \case { SERedeclarationError (SESystemRedeclaration {}) -> True; _ -> False }
isCtorRedeclaration = \case { SERedeclarationError (SECtorRedeclaration {}) -> True; _ -> False }
isDuplicateBinding = \case { SEShadowingError (SEDuplicateBinding {}) -> True; _ -> False }
isShadowedBinding = \case { SEShadowingError (SEShadowedBinding {}) -> True; _ -> False }

isUndefinedVar, isUndefinedCon, isUndefinedType, isUndefinedAlias :: SemError -> Bool
isUndefinedVar = \case { SEUndefinedError (SEUndefinedVar {}) -> True; _ -> False }
isUndefinedCon = \case { SEUndefinedError (SEUndefinedCon {}) -> True; _ -> False }
isUndefinedType = \case { SEUndefinedError (SEUndefinedType {}) -> True; _ -> False }
isUndefinedAlias = \case { SEUndefinedError (SEUndefinedAlias {}) -> True; _ -> False }

isMissingFnDef, isMissingFnImpls, isMissingSystemDef, isMissingSystemImpls :: SemError -> Bool
isMissingFnDef = \case { SEDefinitionError (SEMissingFnDef {}) -> True; _ -> False }
isMissingFnImpls = \case { SEDefinitionError (SEMissingFnImpls {}) -> True; _ -> False }
isMissingSystemDef = \case { SEDefinitionError (SEMissingSystemDef {}) -> True; _ -> False }
isMissingSystemImpls = \case { SEDefinitionError (SEMissingSystemImpls {}) -> True; _ -> False }

isIntegerOutOfBounds, isTypeError, isListElementTypeMismatch, isThenElseTypeMismatch :: SemError -> Bool
isIntegerOutOfBounds = \case { SETypeCheckError (SEIntegerOutOfBounds {}) -> True; _ -> False }
isTypeError = \case { SETypeCheckError (SETypeError {}) -> True; _ -> False }
isListElementTypeMismatch = \case { SETypeCheckError (SEListElementTypeMismatch {}) -> True; _ -> False }
isThenElseTypeMismatch = \case { SETypeCheckError (SEThenElseTypeMismatch {}) -> True; _ -> False }

isResourceInQuery, isUnmarkedZeroSized, isUnmarkedResource, isResultSlotCount, isInvalidResourceSlot :: SemError -> Bool
isResourceInQuery = \case { SESystemError (SEResourceInQuery {}) -> True; _ -> False }
isUnmarkedZeroSized = \case { SESystemError (SEUnmarkedZeroSized {}) -> True; _ -> False }
isUnmarkedResource = \case { SESystemError (SEUnmarkedResource {}) -> True; _ -> False }
isResultSlotCount = \case { SESystemError (SEResultSlotCount {}) -> True; _ -> False }
isInvalidResourceSlot = \case { SESystemError (SEInvalidResourceSlot {}) -> True; _ -> False }

isOptionalPermanent :: SemError -> Bool
isOptionalPermanent = \case { SESystemError (SEOptionalPermanent {}) -> True; _ -> False }

isRemovalWithGroup :: SemError -> Bool
isRemovalWithGroup = \case { SESystemError (SERemovalWithGroup {}) -> True; _ -> False }

isRepeatedInBundle, isResourceInBundle, isUnmarkedInBundle, isNotAComponent :: SemError -> Bool
isRepeatedInBundle = \case { SESystemError (SEInvalidBundle _ _ (RepeatedInBundle _)) -> True; _ -> False }
isResourceInBundle = \case { SESystemError (SEInvalidBundle _ _ (ResourceInBundle _)) -> True; _ -> False }
isUnmarkedInBundle = \case { SESystemError (SEInvalidBundle _ _ (UnmarkedInBundle _)) -> True; _ -> False }
isNotAComponent = \case { SESystemError (SEInvalidBundle _ _ (NotAComponent _)) -> True; _ -> False }

isNotInGroup, isWrittenTwice, isWrittenMarker, isWrittenEntity, isOnlyEntityInGroup :: SemError -> Bool
isNotInGroup = \case { SESystemError (SEInvalidGroupSlot _ _ _ (NotInGroup _)) -> True; _ -> False }
isWrittenTwice = \case { SESystemError (SEInvalidGroupSlot _ _ _ (WrittenTwice _)) -> True; _ -> False }
isWrittenMarker = \case { SESystemError (SEInvalidGroupSlot _ _ _ (WrittenMarker _)) -> True; _ -> False }
isWrittenEntity = \case { SESystemError (SEInvalidGroupSlot _ _ _ WrittenEntity) -> True; _ -> False }
isOnlyEntityInGroup = \case { SESystemError (SEOnlyEntityInGroup {}) -> True; _ -> False }

isInfiniteType, isNotAFunction, isTooManyArgs, isCtorArityMismatch, isFnArityMismatch, isSystemArityMismatch :: SemError -> Bool
isInfiniteType = \case { SETypeCheckError (SEInfiniteType {}) -> True; _ -> False }
isNotAFunction = \case { SETypeCheckError (SENotAFunction {}) -> True; _ -> False }
isTooManyArgs = \case { SETypeCheckError (SETooManyArgs {}) -> True; _ -> False }
isCtorArityMismatch = \case { SETypeCheckError (SECtorArityMismatch {}) -> True; _ -> False }
isFnArityMismatch = \case { SETypeCheckError (SEFnArityMismatch {}) -> True; _ -> False }
isSystemArityMismatch = \case { SETypeCheckError (SESystemArityMismatch {}) -> True; _ -> False }

isIntrinsicOutsideStd, isIntrinsicTypeOutsideStd :: SemError -> Bool
isIntrinsicOutsideStd = \case { SEModifierError (SEIntrinsicOutsideStd {}) -> True; _ -> False }
isIntrinsicTypeOutsideStd = \case { SEDefinitionError (SEIntrinsicTypeOutsideStd {}) -> True; _ -> False }

isUnknownIntrinsic, isIntrinsicArityMismatch :: SemError -> Bool
isUnknownIntrinsic = \case { SEModifierError (SEUnknownIntrinsic {}) -> True; _ -> False }
isIntrinsicArityMismatch = \case { SEModifierError (SEIntrinsicArityMismatch {}) -> True; _ -> False }

isUnsatisfiedConstraint, isAmbiguousConstraint :: SemError -> Bool
isUnsatisfiedConstraint = \case { SETypeCheckError (SEUnsatisfiedConstraint {}) -> True; _ -> False }
isAmbiguousConstraint = \case { SETypeCheckError (SEAmbiguousConstraint {}) -> True; _ -> False }

isUnknownField, isNotARecordType, isInvalidTupleIndex, isNonExhaustiveMatch :: SemError -> Bool
isUnknownField = \case { SETypeCheckError (SEUnknownField {}) -> True; _ -> False }
isNotARecordType = \case { SETypeCheckError (SENotARecordType {}) -> True; _ -> False }
isInvalidTupleIndex = \case { SETypeCheckError (SEInvalidTupleIndex {}) -> True; _ -> False }
isNonExhaustiveMatch = \case { SETypeCheckError (SENonExhaustiveMatch {}) -> True; _ -> False }

isDoubtfulPattern :: SemError -> Bool
isDoubtfulPattern = \case { SETypeCheckError (SEDoubtfulPattern {}) -> True; _ -> False }

-- #### COPY REQUIREMENTS ####

copyRequirementTests :: Test
copyRequirementTests = TestList
   [ named "a @Pod value is cloned" $ assertOutcomes [Clone { inLoop = False }]
      [ "@Pod extern type N;", "fn f (N) -> N;", "fn f x = x;" ]

   , named "an opaque value is rejected" $ assertCopyErrors [(Returned, ParameterNotOwned)]
      [ "extern type H;", "fn f (H) -> H;", "fn f x = x;" ]

   , named "a generic value is cloned if its type is copyable" $ assertOutcomes [requiring ["a"]]
      [ "fn f (a) -> a;", "fn f x = x;" ]

   , named "a conditionally copyable type needs its parameter" $ assertOutcomes [requiring ["a"]]
      [ "@Copyable type Box a = Box a;", "fn f (Box a) -> Box a;", "fn f x = x;" ]

   , named "a conditionally copyable type with an opaque parameter is rejected" $ assertCopyErrors [(Returned, ParameterNotOwned)]
      [ "extern type H;", "@Copyable type Box a = Box a;", "fn f (Box H) -> Box H;", "fn f x = x;" ]

   , named "a type with a copyable parameter needs nothing" $ assertOutcomes [Clone { inLoop = False }]
      [ "@Pod extern type N;", "@Copyable type Box a = Box a;", "fn f (Box N) -> Box N;", "fn f x = x;" ]
   ]

-- | The generics that must be copyable for the clone to exist.
requiring :: [Text] -> NoMoveOutcome
requiring names = CloneIf { inLoop = False, requires = S.fromList [ TyGnr (Ident name) | name <- names ] }

-- | The program declares `f`, whose body only returns its variables:
--   the outcome of every use that is not a move, in order.
assertOutcomes :: [NoMoveOutcome] -> [Text] -> Assertion
assertOutcomes expected declarations = analyze (inModule declarations) >>= \case
   Left errors  -> assertFailure ("unexpected errors: " <> show errors)
   Right result -> assertEqual "outcomes" expected (outcomesOfFunction "f" result.progs)

-- | Why a copy is needed, without the locations.
data CopyReason
   = NameUsedLater
   | ParameterNotOwned
   deriving (Eq, Show)

-- | The program is rejected only because these uses need a copy that cannot be made, in order.
assertCopyErrors :: [(SecondNameKind, CopyReason)] -> [Text] -> Assertion
assertCopyErrors expected declarations = analyze (inModule declarations) >>= \case
   Right _     -> assertFailure "expected an error, but the analysis succeeded"
   Left errors -> assertEqual "errors" expected
      [ (kind, reasonOf cause)
      | SEOwnershipError (SESecondNameNotCopyable { kind, cause }) <- errors
      ]

reasonOf :: NoMoveCause -> CopyReason
reasonOf = \case
   OldNameLive {} -> NameUsedLater
   NotOwned       -> ParameterNotOwned

outcomesOfFunction :: Text -> [Program LivenessAnalyzed] -> [NoMoveOutcome]
outcomesOfFunction name programs =
   [ outcome
   | program <- programs
   , StmtFunc (FnImpl impl) <- program.stmts
   , impl.name == Ident name
   , NoMove { outcome } <- decisionsIn impl.body
   ]

-- | The decisions of every annotated node, in the order of the source.
decisionsIn :: Expr LivenessAnalyzed -> [OwnershipDecision]
decisionsIn = foldMap (maybe [] pure . (.decision))

-- #### ARITY OF FUNCTION VALUES ####

-- | The declarations of the logger examples.
loggerDeclarations :: [Text]
loggerDeclarations =
   [ "extern type S;"
   , "extern fn log (S, S) -> ();"
   , "extern fn withLogger (fn(fn(S, S) -> ()) -> ()) -> ();"
   ]

arityTests :: Test
arityTests = TestList
   [ named "a callback that applies its parameter to two arguments" $ assertAnalyzes $ inModule $ loggerDeclarations ++
      [ "fn run (S) -> ();"
      , "fn run s = withLogger (.\\write -> write s s);"
      ]

   , named "a partial application of the callback parameter" $ assertAnalyzes $ inModule $ loggerDeclarations ++
      [ "fn run (S) -> ();"
      , "fn run s = withLogger (.\\write -> let warn = write s in warn s);"
      ]

   , named "a local helper that applies its parameter to two arguments" $ assertAnalyzes $ inModule $ loggerDeclarations ++
      [ "fn run (S) -> ();"
      , "fn run s = let combine = .\\op a b -> op a b in combine log s s;"
      ]

   , named "the longest application decides the arity" $ assertAnalyzes $ inModule $ loggerDeclarations ++
      [ "fn run (S) -> ();"
      , "fn run s = let relay = .\\write -> let warn = write s, let done = write s s in warn s in relay log;"
      ]

   , named "one argument for a function of two" $ assertRejected isTypeError $ inModule $ loggerDeclarations ++
      [ "fn run (S) -> ();"
      , "fn run s = let warnLogger = .\\write -> write s in warnLogger log;"
      ]

   , named "a curried function for a lambda that applies two arguments" $ assertRejected isTypeError $ inModule $ loggerDeclarations ++
      [ "fn makeLogger (S) -> fn(S) -> ();"
      , "fn makeLogger level = log level;"
      , "fn run (S) -> ();"
      , "fn run s = let relay = .\\f -> f s s in relay makeLogger;"
      ]

   , named "a lambda takes the mark of the expected parameter" $ assertAnalyzes $ inModule
      [ "extern type S;"
      , "extern fn each (fn(*S) -> S) -> ();"
      , "fn run () -> ();"
      , "fn run = each (.\\x -> x);"
      ]

   , named "a lambda may write the mark of the expected parameter" $ assertAnalyzes $ inModule
      [ "extern type S;"
      , "extern fn each (fn(*S) -> S) -> ();"
      , "fn run () -> ();"
      , "fn run = each (.\\ *x -> x);"
      ]

   , named "a lambda may not take what the expected parameter only reads" $ assertRejected isTypeError $ inModule
      [ "extern type S;"
      , "extern fn peek (fn(S) -> S) -> ();"
      , "fn run () -> ();"
      , "fn run = peek (.\\ *x -> x);"
      ]
   ]

-- #### FIELD PATHS ####

-- | A record with a field that cannot be copied and one that can.
stateDeclarations :: [Text]
stateDeclarations =
   [ "@Pod extern type N;"
   , "extern type G;"
   , "type St = St { items : G, count : N };"
   , "extern fn grow (*G) -> G;"
   , "extern fn eat (*G) -> N;"
   , "extern fn bump (N) -> N;"
   ]

fieldPathTests :: Test
fieldPathTests = TestList
   [ named "a moved field is refilled by the update" $ assertOutcomes []
      ( stateDeclarations ++
         [ "fn f (*St) -> St;"
         , "fn f s = s { items = grow s.items, count = bump s.count };"
         ] )

   , named "two elements of a tuple are moved apart" $ assertOutcomes []
      ( stateDeclarations ++
         [ "extern fn both (*G, *G) -> N;"
         , "fn f (*(G, G)) -> N;"
         , "fn f t = both t.0 t.1;"
         ] )

   , named "the same element of a tuple is moved twice" $ assertCopyErrors [(FieldHandedOn, NameUsedLater)]
      ( stateDeclarations ++
         [ "extern fn both (*G, *G) -> N;"
         , "fn f (*(G, G)) -> N;"
         , "fn f t = both t.0 t.0;"
         ] )

   , named "a moved element while the whole tuple is used later" $ assertCopyErrors [(FieldHandedOn, NameUsedLater)]
      ( stateDeclarations ++
         [ "fn f (*(G, G)) -> (G, G);"
         , "fn f t = let a = grow t.0, let b = t in b;"
         ] )

   , named "a moved field while the whole record is used later" $ assertCopyErrors [(FieldHandedOn, NameUsedLater)]
      ( stateDeclarations ++
         [ "fn f (*St) -> St;"
         , "fn f s = let a = grow s.items, let b = s in b;"
         ] )

   , named "a moved field while another field is used later" $ assertOutcomes []
      ( stateDeclarations ++
         [ "fn f (*St) -> N;"
         , "fn f s = let a = grow s.items in bump s.count;"
         ] )

   , named "a field of a bare parameter that is handed on" $ assertCopyErrors [(FieldHandedOn, ParameterNotOwned)]
      ( stateDeclarations ++
         [ "fn f (St) -> G;"
         , "fn f s = s.items;"
         ] )

   , named "a moved field that the update does not refill" $ assertCopyErrors [(FieldHandedOn, NameUsedLater)]
      ( stateDeclarations ++
         [ "fn f (*St) -> St;"
         , "fn f s = s { count = eat s.items };"
         ] )
   ]

-- #### LAMBDA CAPTURES ####

lambdaCaptureTests :: Test
lambdaCaptureTests = TestList
   [ named "a lambda body reads what it captures" $ assertOutcomes [Clone { inLoop = False }]
      [ "@Pod extern type N;"
      , "extern fn make (N) -> N;"
      , "fn f (N) -> N;"
      , "fn f n = let k = make n, let g = .\\x -> k in g n;"
      ]

   , named "a capture lives while the lambda is used" $ assertOutcomes [Clone { inLoop = False }, Clone { inLoop = False }]
      [ "@Pod extern type N;"
      , "extern fn make (N) -> N;"
      , "fn f (N) -> N;"
      , "fn f n = let k = make n, let g = .\\x -> k, let m = k in g m;"
      ]

   , named "a capture is moved when the lambda is not used again" $ assertOutcomes [Clone { inLoop = False }]
      [ "@Pod extern type N;"
      , "extern fn make (N) -> N;"
      , "fn f (N) -> N;"
      , "fn f n = let k = make n, let g = .\\x -> k, let m = k in m;"
      ]

   , named "a lambda captures through another lambda" $ assertOutcomes [Clone { inLoop = False }, Clone { inLoop = False }]
      [ "@Pod extern type N;"
      , "extern fn make (N) -> N;"
      , "fn f (N) -> N;"
      , "fn f n = let k = make n, let g = .\\x -> k, let h = .\\y -> g y, let m = k in h m;"
      ]
   ]

-- #### UNREACHABLE PATTERNS ####

reachabilityTests :: Test
reachabilityTests = TestList
   [ named "a wildcard after every constructor" $ assertUnreachable 1
      [ "fn f (Bool) -> Int;", "fn f True = 1;", "fn f False = 2;", "fn f _ = 3;" ]

   , named "a clause after a wildcard" $ assertUnreachable 1
      [ "fn f (Bool) -> Int;", "fn f _ = 3;", "fn f True = 1;" ]

   , named "every clause after a wildcard" $ assertUnreachable 2
      [ "fn f (Bool) -> Int;", "fn f _ = 3;", "fn f True = 1;", "fn f False = 2;" ]

   , named "a repeated clause" $ assertUnreachable 1
      [ "fn f (Bool) -> Int;", "fn f True = 1;", "fn f True = 2;", "fn f False = 0;" ]

   , named "a redundant match arm" $ assertUnreachable 1
      [ "fn f (Bool) -> Int;", "fn f b = match b with True -> 1, False -> 2, _ -> 3;" ]

   , named "overlapping clauses that each add values" $ assertUnreachable 0
      [ "fn f (Bool, Bool) -> Int;"
      , "fn f True True = 1;"
      , "fn f _ True = 2;"
      , "fn f True _ = 3;"
      , "fn f _ _ = 4;"
      ]

   , named "a clause covered by two earlier ones together" $ assertUnreachable 1
      [ "fn f (Bool, Bool) -> Int;"
      , "fn f True _ = 1;"
      , "fn f False _ = 2;"
      , "fn f _ True = 3;"
      ]

   , named "a nested pattern covered by an earlier one" $ assertUnreachable 1
      [ "type Opt a = Some a | Nope;"
      , "fn f (Opt Bool) -> Int;"
      , "fn f (Some True) = 1;"
      , "fn f (Some _) = 2;"
      , "fn f (Some False) = 3;"
      , "fn f Nope = 4;"
      ]

   , named "a repeated literal" $ assertUnreachable 1
      [ "fn f (Int) -> Int;", "fn f 1 = 1;", "fn f 1 = 2;", "fn f _ = 0;" ]

   , named "the wildcard of a @NonExhaustive type" $ assertUnreachable 0
      [ "@NonExhaustive type Key = Up | Down;"
      , "fn f (Key) -> Int;"
      , "fn f Up = 1;"
      , "fn f Down = 2;"
      , "fn f _ = 3;"
      ]

   , named "a repeated system clause" $ assertUnreachable 1
      [ "type Pos = Pos Bool;"
      , "system Move #(Pos) -> ();"
      , "system Move _ = ();"
      , "system Move (Pos True) = ();"
      ]
   ]

-- | The analysis accepts the program and warns about this many unreachable patterns.
assertUnreachable :: Int -> [Text] -> Assertion
assertUnreachable expected declarations = do
   collected <- newIORef []
   let programs = rights (parseProgram "<test>" <$> inModule declarations)
   let packages = M.fromList [ (program.moduleDef.name, stdPackageName) | program <- programs ]
   result <- runExceptT $
      fullAnalysis
         (\warnings -> modifyIORef collected (++ warnings))
         (const (const (pure ())))
         programs
         packages
         Target64
   warnings <- readIORef collected
   case result of
      Left errors -> assertFailure ("unexpected errors: " <> show errors)
      Right _     -> do
         let unreachableWarnings = filter isUnreachableWarning warnings
         assertEqual "parsed modules" 1 (length programs)
         assertEqual "unreachable patterns" expected (length unreachableWarnings)

isUnreachableWarning :: SemWarning -> Bool
isUnreachableWarning = \case { SWUnreachableClause {} -> True; _ -> False }

-- #### HAND-BACK ####

handBackDeclarations :: [Text]
handBackDeclarations =
   [ "@Pod extern type N;"
   , "extern type C;"
   , "extern type G;"
   , "type St = St { items : G, count : N };"
   , "type Slot = Full G | Empty;"
   , "extern fn tick (*C) -> *C;"
   , "extern fn readN (*C) -> (N, *C);"
   , "extern fn make (N) -> C;"
   , "extern fn copyC (C) -> C;"
   , "extern fn grow (*G) -> G;"
   , "extern fn bump (N) -> N;"
   ]

-- | The program is rejected only for these hand-back problems, in order.
assertHandBack :: [HandBackProblem] -> [Text] -> Assertion
assertHandBack expected declarations = analyze (inModule (handBackDeclarations ++ declarations)) >>= \case
   Right _     -> assertEqual "problems" expected []
   Left errors -> do
      assertEqual "problems" expected
         [ problem | SEOwnershipError (SEHandBackBroken { problem }) <- errors ]
      assertEqual "other errors" []
         [ show error' | error' <- errors, not (isHandBackError error') ]

isHandBackError :: SemError -> Bool
isHandBackError = \case { SEOwnershipError (SEHandBackBroken {}) -> True; _ -> False }

handBackTests :: Test
handBackTests = TestList
   [ named "the parameter itself" $ assertHandBack []
      [ "fn f (*C) -> *C;", "fn f c = c;" ]

   , named "a name bound to the parameter" $ assertHandBack []
      [ "fn f (*C) -> *C;", "fn f c = let d = c in d;" ]

   , named "a record update of the parameter" $ assertHandBack []
      [ "fn f (*St) -> *St;", "fn f s = s { count = bump s.count };" ]

   , named "a tuple refilled from the parts of the parameter" $ assertHandBack []
      [ "fn f (*(G, G)) -> *(G, G);", "fn f (a, b) = (grow a, grow b);" ]

   , named "a record refilled from the parts of the parameter" $ assertHandBack []
      [ "fn f (*St) -> *St;", "fn f (St i c) = St (grow i) (bump c);" ]

   , named "a call that hands the parameter back" $ assertHandBack []
      [ "fn f (*C) -> *C;", "fn f c = tick c;" ]

   , named "a chain of calls that hand it back" $ assertHandBack []
      [ "fn f (*C) -> *C;", "fn f c = let d = tick c in tick d;" ]

   , named "a call that returns the parameter among several results" $ assertHandBack []
      [ "fn f (*C) -> (N, *C);", "fn f c = readN c;" ]

   , named "the results of a call bound to names" $ assertHandBack []
      [ "fn f (*C) -> (N, *C);", "fn f c = let (n, d) = readN c in (n, d);" ]

   , named "every branch hands it back" $ assertHandBack []
      [ "fn f (Bool, *C) -> *C;", "fn f b c = if b then tick c else c;" ]

   , named "a recursive call hands it back" $ assertHandBack []
      [ "fn f (Bool, *C) -> *C;", "fn f b c = if b then c else f True (tick c);" ]

   , named "each result is paired with its own parameter" $ assertHandBack []
      [ "fn f (*C, *C) -> (*C, *C);", "fn f a b = (a, b);" ]

   , named "a new value instead of the parameter" $ assertHandBack [HandsBackFreshValue]
      [ "fn f (*C, N) -> *C;", "fn f c n = make n;" ]

   , named "a name bound to a new value" $ assertHandBack [HandsBackFreshValue]
      [ "fn f (*C, N) -> *C;", "fn f c n = let d = make n in d;" ]

   , named "a call that returns a new value" $ assertHandBack [HandsBackFreshValue]
      [ "fn f (*C) -> *C;", "fn f c = copyC c;" ]

   , named "a branch that returns a new value" $ assertHandBack [HandsBackFreshValue]
      [ "fn f (Bool, *C, N) -> *C;", "fn f b c n = if b then c else make n;" ]

   , named "the other parameter" $ assertHandBack [HandsBackOtherParameter, HandsBackOtherParameter]
      [ "fn f (*C, *C) -> (*C, *C);", "fn f a b = (b, a);" ]

   , named "a copy of the parameter" $ assertHandBack [HandsBackCopy]
      [ "fn f (*N) -> (*N, N);", "fn f n = (n, n);" ]

   , named "a type of several constructors is not refilled" $ assertHandBack [HandsBackFreshValue, HandsBackFreshValue]
      [ "fn f (*Slot) -> *Slot;"
      , "fn f (Full g) = Full (grow g);"
      , "fn f Empty = Empty;" 
      ]
   
   , named "a copy bound by a pattern" $ assertHandBack [HandsBackCopy]
      [ "fn f (*N) -> (*N, N);"
      , "fn f n = match n with m -> (m, n);"
      ]

   , named "the results of a call kept under one name" $ assertHandBack []
      [ "fn f (*C) -> (N, *C);"
      , "fn f c = let r = readN c in r;" 
      ]

   , named "one name for the results of a call that hands nothing back" $ assertHandBack [HandsBackFreshValue]
      [ "extern fn peek (C) -> (N, C);"
      , "fn f (*C) -> (N, *C);"
      , "fn f c = let r = peek c in r;"
      ]

   , named "a generic call hands back the parameter of its declaration" $ assertHandBack []
      [ "extern fn second (*a, *b) -> *b;"
      , "fn f (*C, *C) -> *C;"
      , "fn f x y = second y x;"
      ]

   , named "a generic call hands back another parameter" $ assertHandBack [HandsBackOtherParameter]
      [ "extern fn second (*a, *b) -> *b;"
      , "fn f (*C, *C) -> *C;"
      , "fn f x y = second x y;"
      ]

   , named "a lambda that gives back its parameter" $ assertHandBack []
      [ "extern fn run (fn(*C) -> *C, *C) -> *C;"
      , "fn f (*C) -> *C;"
      , "fn f c = run (.\\ *x -> x) c;"
      ]

   , named "a lambda that gives back its parameter through a call" $ assertHandBack []
      [ "extern fn run (fn(*C) -> *C, *C) -> *C;"
      , "fn f (*C) -> *C;"
      , "fn f c = run (.\\ *x -> tick x) c;"
      ]

   , named "a lambda that returns a new value" $ assertHandBack [HandsBackFreshValue]
      [ "extern fn run (fn(*C) -> *C, *C) -> *C;"
      , "fn f (*C, N) -> *C;"
      , "fn f c n = run (.\\ *x -> make n) c;"
      ]

   , named "a lambda that gives back the other parameter" $ assertHandBack [HandsBackOtherParameter, HandsBackOtherParameter]
      [ "extern fn run (fn(*C, *C) -> (*C, *C), *C, *C) -> (*C, *C);"
      , "fn f (*C, *C) -> (*C, *C);"
      , "fn f a b = run (.\\ *x *y -> (y, x)) a b;"
      ]

   , named "a lambda that gives back its parameter is a plain result where a plain result is expected" $ assertHandBack []
      [ "extern fn run (fn(*C) -> C, *C) -> C;"
      , "fn f (*C) -> C;"
      , "fn f c = run (.\\ *x -> x) c;"
      ]

   , named "the result of a lambda without an expected type" $ assertHandBack []
      [ "fn f (*C) -> *C;"
      , "fn f c = let g = .\\ *x -> x in g c;"
      ]

   , named "a partial application of a * parameter is reported, not a crash" $ assertRejected isNotImplemented $ inModule
      ( stateDeclarations ++
         [ "extern fn pair (*G, *G) -> N;"
         , "fn f (*G, *G) -> N;"
         , "fn f a b = let p = pair a in p b;"
         ] )
   ]

isNotImplemented :: SemError -> Bool
isNotImplemented = \case { SENotImplemented {} -> True; _ -> False }
