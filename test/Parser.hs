{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE LambdaCase #-}
module Parser where

import qualified Data.Text as T

import Control.Monad (unless)

import Data.Text (Text)

import Test.HUnit

import Text.Megaparsec (runParser, errorBundlePretty, MonadParsec (eof), initialPos)

import Xast.AST
import Xast.Parser.Common (Parser)
import Xast.Parser.Expr (pattern', expr)
import Xast.Parser.Extern (extern)
import Xast.Parser.Function (func)
import Xast.Parser.Headers (importDef, moduleDef)
import Xast.Parser.Ident
import Xast.Parser.Literal (intLiteral, literal)
import Xast.Parser.Program (program)
import Xast.Parser.System (system)
import Xast.Parser.Type (type', typeDef)

tests :: Test
tests = TestList
   [ TestLabel "Identifiers" identTests
   , TestLabel "Types"       typeTests
   , TestLabel "Patterns"    patternTests
   , TestLabel "Expressions" exprTests
   , TestLabel "Functions"   functionTests
   , TestLabel "Types"       typeDefTests
   , TestLabel "Extern"      externTests
   , TestLabel "Headers"     headerTests
   , TestLabel "Systems"     systemTests
   , TestLabel "Programs"    programTests
   , TestLabel "Integers"    integerTests
   ]

identTests :: Test
identTests = TestList
   [ TestCase $
      assertParses varIdent "hello"
      (Ident "hello")

   , TestCase $
      assertParses typeIdent "Hello"
      (Ident "Hello")

   , TestCase $
      assertParses genericIdent "a"
      (Ident "a")

   , TestCase $
      assertFails varIdent "Hello"

   , TestCase $
      assertFails typeIdent "hello"

   , TestCase $
      assertFails varIdent "let"

   , TestCase $
      assertFails fnIdent "match"

   , TestCase $
      assertFails fnIdent "use"

   , TestCase $
      assertFails varIdent "module"

   , TestCase $
      assertFails fnIdent "exports"

   , TestCase $
      assertParses fnIdent "map'"
      (Ident "map'")

   , TestCase $
      assertParses varIdent "x'"
      (Ident "x'")
   ]

typeTests :: Test
typeTests = TestList
   [ TestCase $
      assertParses type' "Int"
      (unresolvedType (Ident "Int"))

   , TestCase $
      assertParses type' "a"
      (TyGnr (Ident "a"))

   , TestCase $
      assertParses type' "List Int"
      ( TyApp
         (unresolvedType (Ident "List"))
         (unresolvedType (Ident "Int"))
      )

   , TestCase $
      assertParses type' "()"
      (TyTuple [])

   , TestCase $
      assertParses type' "(Int)"
      (unresolvedType (Ident "Int"))

   , TestCase $
      assertParses type' "(Int, Bool)"
      ( TyTuple
         [ unresolvedType (Ident "Int")
         , unresolvedType (Ident "Bool")
         ]
      )

   , TestCase $
      assertParses type' "fn(Int, Bool) -> String"
      ( TyFn
         [ readOnly (unresolvedType (Ident "Int"))
         , readOnly (unresolvedType (Ident "Bool"))
         ]
         [readOnly (unresolvedType (Ident "String"))]
      )

   , TestCase $
      assertParses type' "fn(*a, b) -> *a"
      ( TyFn [MarkedType Take (TyGnr (Ident "a")), readOnly (TyGnr (Ident "b"))] [MarkedType Take (TyGnr (Ident "a"))] )

   , TestCase $
      assertParses type' "fn(*Console) -> (Int, *Console)"
      ( TyFn
         [MarkedType Take (unresolvedType (Ident "Console"))]
         [readOnly (unresolvedType (Ident "Int")), MarkedType Take (unresolvedType (Ident "Console"))]
      )

   , TestCase $
      assertFails type' "Option *Int"

   , TestCase $
         assertFails type' "fn("
   ]

patternTests :: Test
patternTests = TestList
   [ TestCase $
      assertParses pattern' "_" $
         (PatWildcard info)

   , TestCase $
      assertParses pattern' "x" $
         (PatVar info (Ident "x"))

   , TestCase $
      assertParses pattern' "Just x" $
         (PatCon info (Ident "Just")
            [PatVar info (Ident "x")]
         )

   , TestCase $
      assertParses pattern' "()" $
         (PatTuple info [])

   , TestCase $
      assertParses pattern' "(x)" $
         (PatVar info (Ident "x"))

   , TestCase $
      assertParses pattern' "(x, y)" $
         (PatTuple info
            [ PatVar info (Ident "x")
            , PatVar info (Ident "y")
            ]
         )

   , TestCase $
      assertParses pattern' "[x, y]" $
         (PatList info
            [ PatVar info (Ident "x")
            , PatVar info (Ident "y")
            ]
         )

   , TestCase $
      assertFails pattern' "(x,"
   ]

exprTests :: Test
exprTests = TestLabel "Expr (atoms)" $ TestList
   -- Variables / constructors
   [ TestCase $
      assertParses expr "x" $
         ExpVar info Nothing (Ident "x")

   , TestCase $
      assertParses expr "Point" $
         ExpCon info Nothing (Ident "Point")

   , TestCase $
      assertParses expr "Math.value" $
         ExpVar info (Just (Ident "Math")) (Ident "value")

   , TestCase $
      assertParses expr "Math.Point" $
         ExpCon info (Just (Ident "Math")) (Ident "Point")

   -- Integer / float
   , TestCase $
      assertParses expr "123" $
         ExpLit info (LitInt (int 123))

   , TestCase $
      assertParses expr "0" $
         ExpLit info (LitInt (int 0))

   , TestCase $
      assertParses expr "3.14" $
         ExpLit info (LitDouble 3.14)

   -- Char / string
   , TestCase $
      assertParses expr "'a'" $
         ExpLit info (LitChar 'a')

   , TestCase $
      assertParses expr "\"hello\"" $
         ExpLit info (LitString "hello")

   -- Lists
   , TestCase $
      assertParses expr "[]" $
         ExpList info []

   , TestCase $
      assertParses expr "[1]" $
         ExpList info
               [ ExpLit info (LitInt (int 1))
               ]

   , TestCase $
      assertParses expr "[1, 2, 3]" $
         ExpList info
               [ ExpLit info (LitInt (int 1))
               , ExpLit info (LitInt (int 2))
               , ExpLit info (LitInt (int 3))
               ]

   -- Empty / singleton / tuple
   , TestCase $
      assertParses expr "()" $
         ExpTuple info []

   , TestCase $
      assertParses expr "(1)" $
         ExpLit info (LitInt (int 1))

   , TestCase $
      assertParses expr "(1, 2)" $
         ExpTuple info
               [ ExpLit info (LitInt (int 1))
               , ExpLit info (LitInt (int 2))
               ]

   , TestCase $
      assertParses expr "(1, 2, 3)" $
         ExpTuple info
               [ ExpLit info (LitInt (int 1))
               , ExpLit info (LitInt (int 2))
               , ExpLit info (LitInt (int 3))
               ]

   -- Function application
   , TestCase $
      assertParses expr "f x" $
         ExpApp info
               (ExpVar info Nothing (Ident "f"))
               (ExpVar info Nothing (Ident "x"))

   , TestCase $
      assertParses expr "f x y" $
         ExpApp info
               (ExpApp info
                     (ExpVar info Nothing (Ident "f"))
                     (ExpVar info Nothing (Ident "x")))
               (ExpVar info Nothing (Ident "y"))

   , TestCase $
      assertParses expr "f (g x)" $
         ExpApp info
               (ExpVar info Nothing (Ident "f"))
               (ExpApp info
                     (ExpVar info Nothing (Ident "g"))
                     (ExpVar info Nothing (Ident "x")))

   , TestCase $
      assertParses expr "Just 42" $
         ExpApp info
               (ExpCon info Nothing (Ident "Just"))
               (ExpLit info (LitInt (int 42)))

   , TestCase $
      assertParses expr "Maybe.Just 42" $
         ExpApp info
               (ExpCon info (Just $ Ident "Maybe") (Ident "Just"))
               (ExpLit info (LitInt (int 42)))

   -- Getters
   , TestCase $
      assertParses expr "point.x" $
         ExpVarGetter info
               (ExpVar info Nothing (Ident "point"))
               (GetField $ Ident "x")

   , TestCase $
      assertParses expr "tuple.0" $
         ExpVarGetter info
               (ExpVar info Nothing (Ident "tuple"))
               (GetTupleField 0)

   , TestCase $
      assertParses expr "tuple.15" $
         ExpVarGetter info
               (ExpVar info Nothing (Ident "tuple"))
               (GetTupleField 15)

   , TestCase $
      assertParses expr "point.pos.x" $
         ExpVarGetter info
               (ExpVarGetter info
                     (ExpVar info Nothing (Ident "point"))
                     (GetField $ Ident "pos"))
               (GetField $ Ident "x")

   , TestCase $
      assertParses expr "matrix.0.1" $
         ExpVarGetter info
               (ExpVarGetter info
                     (ExpVar info Nothing (Ident "matrix"))
                     (GetTupleField 0))
               (GetTupleField 1)

   -- Record construction
   , TestCase $
      assertParses expr "Point { x = 1 }" $
         ExpRecConstruct info $
               RecConstruct
                  Nothing
                  (Ident "Point")
                  [ RecAssign
                        (loc $ Ident "x")
                        (ExpLit info $ LitInt (int 1))
                  ]

   , TestCase $
      assertParses expr "Point { x = 1, y = 2 }" $
         ExpRecConstruct info $
               RecConstruct
                  Nothing
                  (Ident "Point")
                  [ RecAssign
                        (loc $ Ident "x")
                        (ExpLit info $ LitInt (int 1))
                  , RecAssign
                        (loc $ Ident "y")
                        (ExpLit info $ LitInt (int 2))
                  ]

   , TestCase $
      assertParses expr "Math.Point { x = 1 }" $
         ExpRecConstruct info $
               RecConstruct
                  (Just $ Ident "Math")
                  (Ident "Point")
                  [ RecAssign
                        (loc $ Ident "x")
                        (ExpLit info $ LitInt (int 1))
                  ]

   , TestCase $
      assertParses expr "Point { x = foo, y = bar }" $
         ExpRecConstruct info $
               RecConstruct
                  Nothing
                  (Ident "Point")
                  [ RecAssign
                        (loc $ Ident "x")
                        (ExpVar info Nothing $ Ident "foo")
                  , RecAssign
                        (loc $ Ident "y")
                        (ExpVar info Nothing $ Ident "bar")
                  ]

   -- Unary operators
   , TestCase $
      assertParses expr "-x" $
         ExpApp info
               (ExpVar info Nothing (Ident "opNeg"))
               (ExpVar info Nothing (Ident "x"))

   , TestCase $
      assertParses expr "!flag" $
         ExpApp info
               (ExpVar info Nothing (Ident "opNot"))
               (ExpVar info Nothing (Ident "flag"))

   -- Simple binary operators
   , TestCase $
      assertParses expr "a + b" $
         ExpApp info
               (ExpApp info
                     (ExpVar info Nothing (Ident "opAdd"))
                     (ExpVar info Nothing (Ident "a")))
               (ExpVar info Nothing (Ident "b"))

   , TestCase $
      assertParses expr "a - b" $
         ExpApp info
               (ExpApp info
                     (ExpVar info Nothing (Ident "opSub"))
                     (ExpVar info Nothing (Ident "a")))
               (ExpVar info Nothing (Ident "b"))

   , TestCase $
      assertParses expr "a * b" $
         ExpApp info
               (ExpApp info
                     (ExpVar info Nothing (Ident "opMul"))
                     (ExpVar info Nothing (Ident "a")))
               (ExpVar info Nothing (Ident "b"))

   , TestCase $
      assertParses expr "a / b" $
         ExpApp info
               (ExpApp info
                     (ExpVar info Nothing (Ident "opDiv"))
                     (ExpVar info Nothing (Ident "a")))
               (ExpVar info Nothing (Ident "b"))

   , TestCase $
      assertParses expr "a % b" $
         ExpApp info
               (ExpApp info
                     (ExpVar info Nothing (Ident "opMod"))
                     (ExpVar info Nothing (Ident "a")))
               (ExpVar info Nothing (Ident "b"))

   , TestCase $
      assertParses expr "a == b" $
         ExpApp info
               (ExpApp info
                     (ExpVar info Nothing (Ident "opEq"))
                     (ExpVar info Nothing (Ident "a")))
               (ExpVar info Nothing (Ident "b"))

   , TestCase $
      assertParses expr "a != b" $
         ExpApp info
               (ExpApp info
                     (ExpVar info Nothing (Ident "opNeq"))
                     (ExpVar info Nothing (Ident "a")))
               (ExpVar info Nothing (Ident "b"))

   , TestCase $
      assertParses expr "a && b" $
         ExpApp info
               (ExpApp info
                     (ExpVar info Nothing (Ident "opAnd"))
                     (ExpVar info Nothing (Ident "a")))
               (ExpVar info Nothing (Ident "b"))

   , TestCase $
      assertParses expr "a || b" $
         ExpApp info
               (ExpApp info
                     (ExpVar info Nothing (Ident "opOr"))
                     (ExpVar info Nothing (Ident "a")))
               (ExpVar info Nothing (Ident "b"))

   , TestCase $
      assertParses expr "a |> f" $
         ExpApp info
               (ExpVar info Nothing (Ident "f"))
               (ExpVar info Nothing (Ident "a"))

   , TestCase $
      assertParses expr "v |> push 1" $
         ExpApp info
               (ExpApp info
                     (ExpVar info Nothing (Ident "push"))
                     (ExpLit info (LitInt (int 1))))
               (ExpVar info Nothing (Ident "v"))

   , TestCase $
      assertParses expr "a <> b" $
         ExpApp info
               (ExpApp info
                     (ExpVar info Nothing (Ident "opConcat"))
                     (ExpVar info Nothing (Ident "a")))
               (ExpVar info Nothing (Ident "b"))

   -- Precedence
   , TestCase $
      assertParses expr "a + b * c" $
         ExpApp info
               (ExpApp info
                     (ExpVar info Nothing (Ident "opAdd"))
                     (ExpVar info Nothing (Ident "a")))
               (ExpApp info
                     (ExpApp info
                           (ExpVar info Nothing (Ident "opMul"))
                           (ExpVar info Nothing (Ident "b")))
                     (ExpVar info Nothing (Ident "c")))

   , TestCase $
      assertParses expr "(a + b) * c" $
         ExpApp info
               (ExpApp info
                     (ExpVar info Nothing (Ident "opMul"))
                     (ExpApp info
                           (ExpApp info
                                 (ExpVar info Nothing (Ident "opAdd"))
                                 (ExpVar info Nothing (Ident "a")))
                           (ExpVar info Nothing (Ident "b"))))
               (ExpVar info Nothing (Ident "c"))

   , TestCase $
      assertParses expr "a == b && c" $
         ExpApp info
               (ExpApp info
                     (ExpVar info Nothing (Ident "opAnd"))
                     (ExpApp info
                           (ExpApp info
                                 (ExpVar info Nothing (Ident "opEq"))
                                 (ExpVar info Nothing (Ident "a")))
                           (ExpVar info Nothing (Ident "b"))))
               (ExpVar info Nothing (Ident "c"))

   , TestCase $
      assertParses expr "a && b || c" $
         ExpApp info
               (ExpApp info
                     (ExpVar info Nothing (Ident "opOr"))
                     (ExpApp info
                           (ExpApp info
                                 (ExpVar info Nothing (Ident "opAnd"))
                                 (ExpVar info Nothing (Ident "a")))
                           (ExpVar info Nothing (Ident "b"))))
               (ExpVar info Nothing (Ident "c"))

   -- Associativity
   , TestCase $
      assertParses expr "a - b - c" $
         ExpApp info
               (ExpApp info
                     (ExpVar info Nothing (Ident "opSub"))
                     (ExpApp info
                           (ExpApp info
                                 (ExpVar info Nothing (Ident "opSub"))
                                 (ExpVar info Nothing (Ident "a")))
                           (ExpVar info Nothing (Ident "b"))))
               (ExpVar info Nothing (Ident "c"))

   , TestCase $
      assertParses expr "a |> b |> c" $
         ExpApp info
               (ExpVar info Nothing (Ident "c"))
               (ExpApp info
                     (ExpVar info Nothing (Ident "b"))
                     (ExpVar info Nothing (Ident "a")))

   , TestCase $
      assertParses expr "a ** b ** c" $
         ExpApp info
               (ExpApp info
                     (ExpVar info Nothing (Ident "opPow"))
                     (ExpVar info Nothing (Ident "a")))
               (ExpApp info
                     (ExpApp info
                           (ExpVar info Nothing (Ident "opPow"))
                           (ExpVar info Nothing (Ident "b")))
                     (ExpVar info Nothing (Ident "c")))

   -- Lambda
   , TestCase $
      assertParses expr ".\\x -> x" $
         ExpLambda info $
               Lambda
                  (params [PatVar info (Ident "x")])
                  (ExpVar info Nothing (Ident "x"))

   , TestCase $
      assertParses expr ".\\x y -> x" $
         ExpLambda info $
               Lambda
                  (params [PatVar info (Ident "x"), PatVar info (Ident "y")])
                  (ExpVar info Nothing (Ident "x"))

   , TestCase $
      assertParses expr ".\\a b c -> c" $
         ExpLambda info $
               Lambda
                  (params [PatVar info (Ident "a"), PatVar info (Ident "b"), PatVar info (Ident "c")])
                  (ExpVar info Nothing (Ident "c"))

   , TestCase $
      assertParses expr ".\\(x, y) -> x" $
         ExpLambda info $
               Lambda
                  (params [PatTuple info [PatVar info (Ident "x"), PatVar info (Ident "y")]])
                  (ExpVar info Nothing (Ident "x"))

   , TestCase $
      assertParses expr ".\\MyStruct a b -> a" $
         ExpLambda info $
               Lambda
                  (params [PatCon info (Ident "MyStruct") [PatVar info (Ident "a"), PatVar info (Ident "b")]])
                  (ExpVar info Nothing (Ident "a"))

   , TestCase $
      assertParses expr ".\\*x y -> x" $
         ExpLambda info $
               Lambda
                  [ LambdaParam Take (PatVar info (Ident "x"))
                  , LambdaParam Read (PatVar info (Ident "y"))
                  ]
                  (ExpVar info Nothing (Ident "x"))

   , TestCase $
      assertParses expr ".\\*(x, y) -> x" $
         ExpLambda info $
               Lambda
                  [LambdaParam Take (PatTuple info [PatVar info (Ident "x"), PatVar info (Ident "y")])]
                  (ExpVar info Nothing (Ident "x"))

   -- If
   , TestCase $
      assertParses expr "if cond then a else b" $
         ExpIfThen info $
               IfThenElse
                  (ExpVar info Nothing (Ident "cond"))
                  (ExpVar info Nothing (Ident "a"))
                  (ExpVar info Nothing (Ident "b"))

   , TestCase $
      assertParses expr "if x then 1 else 2" $
         ExpIfThen info $
               IfThenElse
                  (ExpVar info Nothing (Ident "x"))
                  (ExpLit info $ LitInt (int 1))
                  (ExpLit info $ LitInt (int 2))

   -- Let
   , TestCase $
      assertParses expr "let x = 1 in x" $
         ExpLetIn info $
               LetIn
                  [ Let
                           (PatVar info $ Ident "x")
                           (ExpLit info $ LitInt (int 1))
                  ]
                  (ExpVar info Nothing $ Ident "x")

   , TestCase $
      assertParses expr "let x = 1, let y = 2 in x" $
         ExpLetIn info $
               LetIn
                  [ Let
                           (PatVar info $ Ident "x")
                           (ExpLit info $ LitInt (int 1))
                  , Let
                           (PatVar info $ Ident "y")
                           (ExpLit info $ LitInt (int 2))
                  ]
                  (ExpVar info Nothing $ Ident "x")

   , TestCase $
      assertParses expr "let (a, b) = pair in a" $
         ExpLetIn info $
               LetIn
                  [ Let
                           (PatTuple info
                              [ PatVar info $ Ident "a"
                              , PatVar info $ Ident "b"
                              ])
                           (ExpVar info Nothing $ Ident "pair")
                  ]
                  (ExpVar info Nothing $ Ident "a")

   -- Match
   , TestCase $
      assertParses expr "match x with _ -> 0" $
         ExpMatch info $
               Match
                  (ExpVar info Nothing $ Ident "x")
                  [ MatchWing
                        (PatWildcard info)
                        (ExpLit info $ LitInt (int 0))
                  ]
                  False

   , TestCase $
      assertParses expr "match x with Just y -> y, Nothing -> 0" $
         ExpMatch info $
               Match
                  (ExpVar info Nothing $ Ident "x")
                  [ MatchWing
                        (PatCon info
                              (Ident "Just")
                              [PatVar info $ Ident "y"])
                        (ExpVar info Nothing $ Ident "y")

                  , MatchWing
                        (PatCon info
                              (Ident "Nothing")
                              [])
                        (ExpLit info $ LitInt (int 0))
                  ]
                  False

   , TestCase $
      assertParses expr "match xs with [] -> 0, _ -> 1" $
         ExpMatch info $
               Match
                  (ExpVar info Nothing $ Ident "xs")
                  [ MatchWing
                     (PatList info [])
                     (ExpLit info $ LitInt (int 0))

                  , MatchWing
                     (PatWildcard info)
                     (ExpLit info $ LitInt (int 1))
                  ]
                  False

   -- Failure cases
   , TestCase $
      assertFails expr ""

   , TestCase $
      assertFails expr "("

   , TestCase $
      assertFails expr ")"

   , TestCase $
      assertFails expr "["

   , TestCase $
      assertFails expr "]"

   , TestCase $
      assertFails expr "(1,"

   , TestCase $
      assertFails expr "[1,"

   , TestCase $
      assertFails expr "."

   , TestCase $
      assertFails expr ".\\"

   , TestCase $
      assertFails expr ".\\ -> x"

   , TestCase $
      assertFails expr ".\\x"

   , TestCase $
      assertFails expr ".\\x ->"

   , TestCase $
      assertFails expr "if"

   , TestCase $
      assertFails expr "if x"

   , TestCase $
      assertFails expr "if x then"

   , TestCase $
      assertFails expr "if x then y"

   , TestCase $
      assertFails expr "if x else y"

   , TestCase $
      assertFails expr "if then x else y"

   , TestCase $
      assertFails expr "let"

   , TestCase $
      assertFails expr "let x"

   , TestCase $
      assertFails expr "let x ="

   , TestCase $
      assertFails expr "let x = 1"

   , TestCase $
      assertFails expr "let in x"

   , TestCase $
      assertFails expr "let x = 1 in"

   , TestCase $
      assertFails expr "match"

   , TestCase $
      assertFails expr "match x"

   , TestCase $
      assertFails expr "match x with"

   , TestCase $
      assertFails expr "match x with _"

   , TestCase $
      assertFails expr "match x with _ ->"

   , TestCase $
      assertFails expr "Point {"

   , TestCase $
      assertFails expr "Point { x"

   , TestCase $
      assertFails expr "Point { x ="

   , TestCase $
      assertFails expr "point."

   , TestCase $
      assertFails expr "point..x"

   , TestCase $
      assertFails expr ".0"

   -- Binary operators
   , TestCase $
      assertFails expr "+"

   , TestCase $
      assertFails expr "*"

   , TestCase $
      assertFails expr "1 +"

   , TestCase $
      assertFails expr "+ 1"

   , TestCase $
      assertFails expr "1 *"

   , TestCase $
      assertFails expr "* 1"

   , TestCase $
      assertFails expr "1 + * 2"

   , TestCase $
      assertFails expr "1 &&"

   , TestCase $
      assertFails expr "1 ||"

   , TestCase $
      assertFails expr "1 =="

   , TestCase $
      assertFails expr "1 !="

   , TestCase $
      assertFails expr "1 |>"

   , TestCase $
      assertFails expr "1 <>"

   , TestCase $
      assertFails expr "** 2"

   , TestCase $
      assertFails expr "1 **"
   ]

functionTests :: Test
functionTests = TestLabel "Functions" $ TestList
   -- Function declarations
   [ TestCase $
      assertParsesIgnoringLocations withTestLocationFunc func
         "fn add(Int, Int) -> Int;"
         (FnDef $
            FuncDef
                  testLocation
                  []
                  (Ident "add")
                  (map readArg [ (loc $ unresolvedType $ Ident "Int")
                  , (loc $ unresolvedType $ Ident "Int")
                  ])
                  [readArg (loc $ unresolvedType $ Ident "Int")])

   , TestCase $
      assertParsesIgnoringLocations withTestLocationFunc func
         "fn id(a) -> a;"
         (FnDef $
            FuncDef
                  testLocation
                  []
                  (Ident "id")
                  (map readArg [(loc $ TyGnr $ Ident "a")])
                  [readArg (loc $ TyGnr $ Ident "a")])

   , TestCase $
      assertParsesIgnoringLocations withTestLocationFunc func
         "fn push(Int, *Vec Int) -> *Vec Int;"
         (FnDef $
            FuncDef
                  testLocation
                  []
                  (Ident "push")
                  [ loc (readOnly (unresolvedType (Ident "Int")))
                  , loc (MarkedType Take (TyApp (unresolvedType (Ident "Vec")) (unresolvedType (Ident "Int"))))
                  ]
                  [loc (MarkedType Take (TyApp (unresolvedType (Ident "Vec")) (unresolvedType (Ident "Int"))))])

   , TestCase $
      assertParsesIgnoringLocations withTestLocationFunc func
         "fn makePoint() -> Point;"
         (FnDef $
            FuncDef
                  testLocation
                  []
                  (Ident "makePoint")
                  []
                  [readArg (loc $ unresolvedType $ Ident "Point")])

   -- Function implementations
   , TestCase $
      assertParsesIgnoringLocations withTestLocationFunc func
         "fn id x = x;"
         (FnImpl $
            FuncImpl
                  testLocation
                  (Ident "id")
                  [PatVar info $ Ident "x"]
                  (ExpVar info Nothing $ Ident "x"))

   , TestCase $
      assertParsesIgnoringLocations withTestLocationFunc func
         "fn const a b = a;"
         (FnImpl $
            FuncImpl
                  testLocation
                  (Ident "const")
                  [ PatVar info $ Ident "a"
                  , PatVar info $ Ident "b"
                  ]
                  (ExpVar info Nothing $ Ident "a"))

   , TestCase $
      assertParsesIgnoringLocations withTestLocationFunc func
         "fn fst (a, b) = a;"
         (FnImpl $
            FuncImpl
                  testLocation
                  (Ident "fst")
                  [PatTuple info
                     [ PatVar info $ Ident "a"
                     , PatVar info $ Ident "b"
                     ]]
                  (ExpVar info Nothing $ Ident "a"))

   , TestCase $
      assertParsesIgnoringLocations withTestLocationFunc func
         "fn isEmpty [] = True;"
         (FnImpl $
            FuncImpl
                  testLocation
                  (Ident "isEmpty")
                  [PatList info []]
                  (ExpCon info Nothing $ Ident "True"))

   -- Failures
   , TestCase $
      assertFails func "fn"

   , TestCase $
      assertFails func "fn foo"

   , TestCase $
      assertFails func "fn foo()"

   , TestCase $
      assertFails func "fn foo ="

   , TestCase $
      assertFails func "fn foo x"

   , TestCase $
      assertFails func "fn foo(Int)"

   , TestCase $
      assertFails func "fn foo(Int) ->"

   , TestCase $
      assertFails func "fn foo(Int) Int;"
   ]

typeDefTests :: Test
typeDefTests = TestLabel "Type definitions" $ TestList
   -- Modifiers
   [ TestCase $
      assertParsesIgnoringLocations withTestLocationTypeDef typeDef
         "@Copyable(cloneVec) type Vec = Vec;"
         (TypeDef
               testLocation
               [ModCopyable (Just (Ident "cloneVec"))]
               (Ident "Vec")
               []
               [ Ctor testLocation (Ident "Vec") PUnit ])

   , TestCase $
      assertFails typeDef "@Intrinsic type Vec = Vec;"

   -- Unit constructor
   , TestCase $
      assertParsesIgnoringLocations withTestLocationTypeDef typeDef
         "type Bool = True | False;"
         (TypeDef
               testLocation
               []
               (Ident "Bool")
               []
               [ Ctor testLocation (Ident "True") PUnit
               , Ctor testLocation (Ident "False") PUnit
               ])

   -- Tuple constructor
   , TestCase $
      assertParsesIgnoringLocations withTestLocationTypeDef typeDef
         "type Maybe a = Just a | Nothing;"
         (TypeDef
               testLocation
               []
               (Ident "Maybe")
               [Ident "a"]
               [ Ctor
                        testLocation
                        (Ident "Just")
                        (PTuple
                           [(loc $ TyGnr $ Ident "a")])
               , Ctor
                        testLocation
                        (Ident "Nothing")
                        PUnit
               ])

   , TestCase $
      assertParsesIgnoringLocations withTestLocationTypeDef typeDef
         "type Either a b = Left a | Right b;"
         (TypeDef
               testLocation
               []
               (Ident "Either")
               [Ident "a", Ident "b"]
               [ Ctor
                        testLocation
                        (Ident "Left")
                        (PTuple [(loc $ TyGnr $ Ident "a")])
               , Ctor
                        testLocation
                        (Ident "Right")
                        (PTuple [(loc $ TyGnr $ Ident "b")])
               ])

   -- Record constructor
   , TestCase $
      assertParsesIgnoringLocations withTestLocationTypeDef typeDef
         "type Point = Point { x : Int, y : Int };"
         (TypeDef
               testLocation
               []
               (Ident "Point")
               []
               [ Ctor
                        testLocation
                        (Ident "Point")
                        (PRecord
                           [ Field
                              (Ident "x")
                              (loc $ unresolvedType $ Ident "Int")
                           , Field
                              (Ident "y")
                              (loc $ unresolvedType $ Ident "Int")
                           ])
               ])

   -- Multiple constructors
   , TestCase $
      assertParsesIgnoringLocations withTestLocationTypeDef typeDef
         "type Shape = Circle Float | Rectangle Float Float;"
         (TypeDef
               testLocation
               []
               (Ident "Shape")
               []
               [ Ctor
                        testLocation
                        (Ident "Circle")
                        (PTuple
                           [(loc $ unresolvedType $ Ident "Float")])
               , Ctor
                        testLocation
                        (Ident "Rectangle")
                        (PTuple
                           [ (loc $ unresolvedType $ Ident "Float")
                           , (loc $ unresolvedType $ Ident "Float")
                           ])
               ])

   -- Failures
   , TestCase $
      assertFails typeDef "type"

   , TestCase $
      assertFails typeDef "type Foo"

   , TestCase $
      assertFails typeDef "type Foo ="

   , TestCase $
      assertFails typeDef "type Foo = |"

   , TestCase $
      assertFails typeDef "type Foo = Bar("

   , TestCase $
      assertFails typeDef "type Foo = Bar {"

   , TestCase $
      assertFails typeDef "type Foo = Bar { x : }"

   , TestCase $
      assertFails typeDef "type Foo = Bar { x Int }"
   ]

externTests :: Test
externTests = TestLabel "Extern" $ TestList
   -- Extern functions
   [ TestCase $
      assertParsesIgnoringLocations withTestLocationExtern extern
         "extern fn puts(String) -> Int;"
         (ExtFunc $
            ExternFunc
                  testLocation
                  []
                  (Ident "puts")
                  (map readArg [(loc $ unresolvedType $ Ident "String")])
                  [readArg (loc $ unresolvedType $ Ident "Int")])

   , TestCase $
      assertParsesIgnoringLocations withTestLocationExtern extern
         "extern fn malloc(Int) -> Ptr;"
         (ExtFunc $
            ExternFunc
                  testLocation
                  []
                  (Ident "malloc")
                  (map readArg [(loc $ unresolvedType $ Ident "Int")])
                  [readArg (loc $ unresolvedType $ Ident "Ptr")])

   , TestCase $
        assertParsesIgnoringLocations withTestLocationExtern extern
           "extern fn panic() -> Never;"
           (ExtFunc $
              ExternFunc
                    testLocation
                    []
                    (Ident "panic")
                    []
                    [readArg (loc $ unresolvedType $ Ident "Never")])

   , TestCase $
      assertParsesIgnoringLocations withTestLocationExtern extern
         "@Intrinsic @Inline @CompileTime extern fn opAdd(number, number) -> number;"
         (ExtFunc $
            ExternFunc
                  testLocation
                  [ModIntrinsic, ModInline, ModCompileTime]
                  (Ident "opAdd")
                  (map readArg [loc (TyInt TyNumber), loc (TyInt TyNumber)])
                  [readArg (loc (TyInt TyNumber))])

   , TestCase $
      assertFails extern "@Parallel extern fn f() -> Int;"

   , TestCase $
      assertFails extern "@Inline @Inline extern fn f() -> Int;"

   -- Extern types
   , TestCase $
      assertParsesIgnoringLocations withTestLocationExtern extern
         "extern type CString;"
         (ExtType $
            ExternType
                  testLocation
                  []
                  (Ident "CString")
                  [])

   , TestCase $
      assertParsesIgnoringLocations withTestLocationExtern extern
         "extern type Ptr a;"
         (ExtType $
            ExternType
                  testLocation
                  []
                  (Ident "Ptr")
                  [Ident "a"])

   , TestCase $
      assertParsesIgnoringLocations withTestLocationExtern extern
         "extern type Either a b;"
         (ExtType $
            ExternType
                  testLocation
                  []
                  (Ident "Either")
                  [Ident "a", Ident "b"])

   , TestCase $
      assertParsesIgnoringLocations withTestLocationExtern extern
         "@Pod extern type Int;"
         (ExtType $
            ExternType
                  testLocation
                  [ModPod]
                  (Ident "Int")
                  [])

   , TestCase $
      assertParsesIgnoringLocations withTestLocationExtern extern
         "@Drop(freeVector) @Copyable(cloneVector) extern type FFIVector;"
         (ExtType $
            ExternType
                  testLocation
                  [ModDrop (Ident "freeVector"), ModCopyable (Just (Ident "cloneVector"))]
                  (Ident "FFIVector")
                  [])

   , TestCase $ assertFails extern "@Intrinsic extern type Int;"

   -- Failures
   , TestCase $ assertFails extern "extern"
   , TestCase $ assertFails extern "extern fn"
   , TestCase $ assertFails extern "extern fn foo"
   , TestCase $ assertFails extern "extern fn foo("
   , TestCase $ assertFails extern "extern fn foo()"
   , TestCase $ assertFails extern "extern fn foo() ->"
   , TestCase $ assertFails extern "extern type"
   , TestCase $ assertFails extern "extern type a"
   ]

headerTests :: Test
headerTests = TestLabel "Headers" $ TestList
   -- Modules
   [ TestCase $
      assertParsesIgnoringLocations withTestLocationModuleDef moduleDef
         "module Main exports *"
         (ModuleDef
               testLocation
               (Module [Ident "Main"])
               (loc ExpFull))

   , TestCase $
      assertParsesIgnoringLocations withTestLocationModuleDef moduleDef
         "module Foo.Bar exports *"
         (ModuleDef
               testLocation
               (Module
                  [ Ident "Foo"
                  , Ident "Bar"
                  ])
               (loc ExpFull))

   , TestCase $
      assertParsesIgnoringLocations withTestLocationModuleDef moduleDef
         "module Game.Player exports { Player, spawn }"
         (ModuleDef
               testLocation
               (Module
                  [ Ident "Game"
                  , Ident "Player"
                  ])
               (loc $ ExpSelect
                     [ ExportItem (Ident "Player") NoMembers
                     , ExportItem (Ident "spawn") NoMembers
                     ]))

   , TestCase $
      assertParsesIgnoringLocations withTestLocationModuleDef moduleDef
         "module Game exports { Option(..), Player(Player, name), Vec }"
         (ModuleDef
               testLocation
               (Module [ Ident "Game" ])
               (loc $ ExpSelect
                     [ ExportItem (Ident "Option") AllMembers
                     , ExportItem (Ident "Player") (SomeMembers [Ident "Player", Ident "name"])
                     , ExportItem (Ident "Vec") NoMembers
                     ]))

   , TestCase $ assertFails moduleDef "module Foo exports { inc(..) }"

   -- Imports
   , TestCase $
      assertParses importDef
         "use Math *"
         (loc $
            ImportDef
               (Module [Ident "Math"])
               ImpFull)

   , TestCase $
      assertParses importDef
         "use Math as M"
         (loc $
            ImportDef
               (Module [Ident "Math"])
               (ImpAlias $
                  loc $
                     Ident "M"))

   , TestCase $
      assertParses importDef
         "use Math { sin, cos }"
         (loc $
            ImportDef
               (Module [Ident "Math"])
               (ImpSelect
                  [ loc $ Ident "sin"
                  , loc $ Ident "cos"
                  ]))

   , TestCase $
      assertParses importDef
         "use Foo.Bar { Baz, qux }"
         (loc $
            ImportDef
               (Module
                  [ Ident "Foo"
                  , Ident "Bar"
                  ])
               (ImpSelect
                  [ loc $ Ident "Baz"
                  , loc $ Ident "qux"
                  ]))

   -- Failures
   , TestCase $ assertFails moduleDef "module"
   , TestCase $ assertFails moduleDef "module Foo"
   , TestCase $ assertFails moduleDef "module Foo exports"
   , TestCase $ assertFails moduleDef "module Foo exports {}"
   , TestCase $ assertFails importDef "use"
   , TestCase $ assertFails importDef "use Foo"
   , TestCase $ assertFails importDef "use Foo as"
   , TestCase $ assertFails importDef "use Foo {}"
   , TestCase $ assertFails importDef "use Foo {,}"
   ]

systemTests :: Test
systemTests = TestLabel "Systems" $ TestList
   -- Definitions
   [ TestCase $
      assertParsesIgnoringLocations withTestLocationSystem system
         "system Move -> ();"
         (SysDef $
            SystemDef
                  testLocation
                  []
                  (Ident "Move")
                  []
                  (loc $ TyTuple [])
                  [])

   , TestCase $
      assertParsesIgnoringLocations withTestLocationSystem system
         "system Move #(Position) -> ();"
         (SysDef $
            SystemDef
                  testLocation
                  []
                  (Ident "Move")
                  [QueriedEntity
                     [(loc $ unresolvedType $ Ident "Position")]]
                  (loc $ TyTuple [])
                  [])

   , TestCase $
      assertParsesIgnoringLocations withTestLocationSystem system
         "system Move #(Position, Velocity) -> ();"
         (SysDef $
            SystemDef
                  testLocation
                  []
                  (Ident "Move")
                  [QueriedEntity
                     [ (loc $ unresolvedType $ Ident "Position")
                     , (loc $ unresolvedType $ Ident "Velocity")
                     ]]
                  (loc $ TyTuple [])
                  [])

   , TestCase $
      assertParsesIgnoringLocations withTestLocationSystem system
         "system Move with Time -> ();"
         (SysDef $
            SystemDef
                  testLocation
                  []
                  (Ident "Move")
                  []
                  (loc $ TyTuple [])
                  [loc (readOnly (unresolvedType (Ident "Time")))])

   , TestCase $
      assertParsesIgnoringLocations withTestLocationSystem system
         "system Move #(Position) with *Console, Gravity -> ();"
         (SysDef $
            SystemDef
                  testLocation
                  []
                  (Ident "Move")
                  [QueriedEntity
                     [(loc $ unresolvedType $ Ident "Position")]]
                  (loc $ TyTuple [])
                  [ loc (MarkedType Take (unresolvedType (Ident "Console")))
                  , loc (readOnly (unresolvedType (Ident "Gravity")))
                  ])

   , TestCase $
      assertParsesIgnoringLocations withTestLocationSystem system
         "@Pipeline(Physics) system Move -> ();"
         (SysDef $
            SystemDef
                  testLocation
                  [ModPipeline $ Ident "Physics"]
                  (Ident "Move")
                  []
                  (loc $ TyTuple [])
                  [])

   -- Implementations
   , TestCase $
      assertParsesIgnoringLocations withTestLocationSystem system
         "system Move = pos;"
         (SysImpl $
            SystemImpl
                  testLocation
                  (Ident "Move")
                  []
                  Nothing
                  (ExpVar info Nothing $ Ident "pos"))

   , TestCase $
      assertParsesIgnoringLocations withTestLocationSystem system
         "system Move pos vel = pos;"
         (SysImpl $
            SystemImpl
                  testLocation
                  (Ident "Move")
                  [EntityPattern
                     [ EntPatBinding (PatVar info $ Ident "pos") AccessRead
                     , EntPatBinding (PatVar info $ Ident "vel") AccessRead
                     ]]
                  Nothing
                  (ExpVar info Nothing $ Ident "pos"))

   , TestCase $
      assertParsesIgnoringLocations withTestLocationSystem system
         "system Move with dt = dt;"
         (SysImpl $
            SystemImpl
                  testLocation
                  (Ident "Move")
                  []
                  (Just
                     [PatVar info $ Ident "dt"])
                  (ExpVar info Nothing $ Ident "dt"))

   -- Failures
   , TestCase $ assertFails system "system"
   , TestCase $ assertFails system "system Move"
   , TestCase $ assertFails system "system Move ->"
   , TestCase $ assertFails system "system Move ="
   , TestCase $ assertFails system "system Move #("
   , TestCase $ assertFails system "@label ="
   ]

programTests :: Test
programTests = TestLabel "Programs" $ TestList
   [ TestCase $
      let src = T.unlines
            [ "module Main exports *"
            , "fn main () -> Int;"
            ]
      in assertParsesProgram src
         (Program
            (ModuleDef
                  testLocation
                  (Module [Ident "Main"])
                  (loc ExpFull))
            []
            [ StmtFunc $
                  FnDef $
                     FuncDef
                           testLocation
                           []
                           (Ident "main")
                           []
                           [readArg (loc $ unresolvedType $ Ident "Int")]
            ]
            src)

   , TestCase $
      let src = T.unlines
            [ "module Main exports *"
            , "extern type CString;"
            ]
      in assertParsesProgram src
         (Program
            (ModuleDef
                  testLocation
                  (Module [Ident "Main"])
                  (loc ExpFull))
            []
            [ StmtExtern $
                  ExtType $
                     ExternType
                           testLocation
                           []
                           (Ident "CString")
                           []
            ]
            src)

   , TestCase $
      let src = T.unlines
            [ "module Game.Main exports *"
            , "use Math *"
            , "type Bool = True | False;"
            ]
      in assertParsesProgram src
         (Program
            (ModuleDef
                  testLocation
                  (Module
                     [Ident "Game", Ident "Main"])
                  (loc ExpFull))
            [loc $
               ImportDef
                  (Module [Ident "Math"])
                  ImpFull]
            [ StmtTypeDef $
                  TypeDef
                        testLocation
                        []
                        (Ident "Bool")
                        []
                        [ Ctor testLocation (Ident "True") PUnit
                        , Ctor testLocation (Ident "False") PUnit
                        ]
            ]
            src)

   -- a module without declarations, which only re-exports what it imports
   , TestCase $
      let src = T.unlines
            [ "module Prelude exports { inc }"
            , "use Math *"
            ]
      in assertParsesProgram src
         (Program
            (ModuleDef
                  testLocation
                  (Module [Ident "Prelude"])
                  (loc (ExpSelect [ExportItem (Ident "inc") NoMembers])))
            [loc $
               ImportDef
                  (Module [Ident "Math"])
                  ImpFull]
            []
            src)

   -- Failures
   , TestCase $
      assertFails program ""

   , TestCase $
      assertFails program
         "fn main () -> Int;"

   , TestCase $
      assertFails program $
         T.unlines
            [ "@mode = \"invalid\""
            , "module Main exports *"
            , "fn main () -> Int;"
            ]

   , TestCase $
      assertFails program $
         T.unlines
            [ "module Main exports *"
            , "use"
            ]

   , TestCase $
      assertFails program $
         T.unlines
            [ "module Main exports *"
            , "unknown"
            ]
   ]

integerTests :: Test
integerTests = TestList
   [ TestLabel "decimal" $ integerCases
      [ ("0", int 0)
      , ("7", int 7)
      , ("1234567890", int 1234567890)
      , ("007", int 7)
      ]

   , TestLabel "hexadecimal" $ integerCases
      [ ("0x0", int 0)
      , ("0xff", int 255)
      , ("0xFF", int 255)
      , ("0xDeadBeef", int 3735928559)
      , ("0x007f", int 127)
      ]

   , TestLabel "binary" $ integerCases
      [ ("0b0", int 0)
      , ("0b1", int 1)
      , ("0b1010", int 10)
      , ("0b00001111", int 15)
      ]

   , TestLabel "octal" $ integerCases
      [ ("0o0", int 0)
      , ("0o7", int 7)
      , ("0o17", int 15)
      , ("0o755", int 493)
      ]

   , TestLabel "every suffix" $ integerCases
      [ ("5b", suffixed Byte 5)
      , ("5s", suffixed Short 5)
      , ("5l", suffixed Long 5)
      , ("5z", suffixed Size 5)
      , ("5u", suffixed UInt 5)
      , ("5ub", suffixed UByte 5)
      , ("5us", suffixed UShort 5)
      , ("5ul", suffixed ULong 5)
      , ("5uz", suffixed USize 5)
      ]

   , TestLabel "suffixes in any case" $ integerCases
      [ ("5L", suffixed Long 5)
      , ("5U", suffixed UInt 5)
      , ("5UL", suffixed ULong 5)
      , ("5Ul", suffixed ULong 5)
      , ("5uZ", suffixed USize 5)
      ]

   , TestLabel "suffixes after binary and octal" $ integerCases
      [ ("0b101u", suffixed UInt 5)
      , ("0b101ub", suffixed UByte 5)
      , ("0b1b", suffixed Byte 1)
      , ("0o17l", suffixed Long 15)
      , ("0o17uz", suffixed USize 15)
      ]

   , TestLabel "a hexadecimal suffix follows an underscore" $ integerCases
      [ ("0xff_b", suffixed Byte 255)
      , ("0xff_s", suffixed Short 255)
      , ("0xff_l", suffixed Long 255)
      , ("0xff_z", suffixed Size 255)
      , ("0xff_u", suffixed UInt 255)
      , ("0xff_ub", suffixed UByte 255)
      , ("0xff_us", suffixed UShort 255)
      , ("0xff_ul", suffixed ULong 255)
      , ("0xff_uz", suffixed USize 255)
      , ("0xff_UL", suffixed ULong 255)
      ]

   , TestLabel "without an underscore b is a hexadecimal digit" $ integerCases
      [ ("0x1b", int 27)
      , ("0xffb", int 4091)
      , ("0x1_b", suffixed Byte 1)
      ]

   -- `0b` with no binary digits is zero with the Byte suffix
   , TestLabel "zero with the Byte suffix" $ integerCases
      [ ("0b", suffixed Byte 0)
      , ("0B", suffixed Byte 0)
      ]

   -- ranges are checked by the semantic analyzer, so any size parses
   , TestLabel "values of any size" $ integerCases
      [ ("256ub", suffixed UByte 256)
      , ("18446744073709551615ul", suffixed ULong 18446744073709551615)
      , ("123456789012345678901234567890", int 123456789012345678901234567890)
      , ("0xFFFFFFFFFFFFFFFF_ul", suffixed ULong 18446744073709551615)
      ]

   , TestLabel "trailing space and comments are skipped" $ integerCases
      [ ("42   ", int 42)
      , ("42 -- the answer", int 42)
      , ("42ul\n", suffixed ULong 42)
      ]

   , TestLabel "malformed integers" $ TestList $ map integerFailure
      [ ""
      , "u"
      , "-1"
      , "+1"
      , " 1"
      , "0x"
      , "0o"
      , "0xg"
      , "0o8"
      , "0b2"
      , "0X1F"
      , "0O17"
      , "1_000"
      , "5_ul"
      , "5 u"
      , "5uu"
      , "5lu"
      , "0xffu"
      , "0xff_"
      , "0xff__u"
      , "0b101_u"
      , "12abc"
      ]

   , TestLabel "a fraction or an exponent makes it not an integer" $ TestList
      [ TestCase $ assertParses literal "10" (LitInt (int 10))
      , TestCase $ assertParses literal "10.5" (LitDouble 10.5)
      , TestCase $ assertParses literal "10.5f" (LitFloat 10.5)
      , TestCase $ assertParses literal "1e3" (LitDouble 1000)
      , TestCase $ assertFails literal "10f"
      , TestCase $ assertFails literal "10."
      ]

   , TestLabel "a minus before a number is part of the literal" $ TestList
      [ TestCase $ assertParses expr "-1" (ExpLit info (LitInt (int (-1))))
      , TestCase $ assertParses expr "- 1" (ExpLit info (LitInt (int (-1))))
      , TestCase $ assertParses expr "-128b" (ExpLit info (LitInt (suffixed Byte (-128))))
      , TestCase $ assertParses expr "-0xff_l" (ExpLit info (LitInt (suffixed Long (-255))))
      , TestCase $ assertParses expr "-2.5" (ExpLit info (LitDouble (-2.5)))
      , TestCase $ assertParses expr "-2.5f" (ExpLit info (LitFloat (-2.5)))
      , TestCase $ assertParses expr "-(1)" (ExpLit info (LitInt (int (-1))))
      , TestCase $ assertParses expr "-(-5)" (ExpLit info (LitInt (int 5)))
      ]

   , TestLabel "a minus before anything else applies opNeg" $ TestList
      [ TestCase $ assertParses expr "-x" $
         negated (ExpVar info Nothing (Ident "x"))
      , TestCase $ assertParses expr "-f 1" $
         negated (ExpApp info (ExpVar info Nothing (Ident "f")) (ExpLit info (LitInt (int 1))))
      , TestCase $ assertParses expr "-'a'" $
         negated (ExpLit info (LitChar 'a'))
      ]

   , TestLabel "a minus between two expressions is a subtraction" $ TestList
      [ TestCase $ assertParses expr "a - 1" (subtraction "a" (int 1))
      , TestCase $ assertParses expr "a -1" (subtraction "a" (int 1))
      ]

   , TestLabel "a negative argument needs parentheses" $ TestCase $
      assertParses expr "f (-1)" $
         ExpApp info
            (ExpVar info Nothing (Ident "f"))
            (ExpLit info (LitInt (int (-1))))

   , TestLabel "negative number patterns" $ TestList
      [ TestCase $ assertParses pattern' "-1" (PatLit info (LitInt (int (-1))))
      , TestCase $ assertParses pattern' "- 1" (PatLit info (LitInt (int (-1))))
      , TestCase $ assertParses pattern' "-128b" (PatLit info (LitInt (suffixed Byte (-128))))
      , TestCase $ assertParses pattern' "-2.5" (PatLit info (LitDouble (-2.5)))
      , TestCase $ assertParses pattern' "-2.5f" (PatLit info (LitFloat (-2.5)))
      , TestCase $ assertParses pattern' "Some -1" $
         PatCon info (Ident "Some") [PatLit info (LitInt (int (-1)))]
      , TestCase $ assertParses pattern' "(x, -1)" $
         PatTuple info [PatVar info (Ident "x"), PatLit info (LitInt (int (-1)))]
      ]

   , TestLabel "only a number may follow a minus in a pattern" $ TestList
      [ TestCase $ assertFails pattern' "-x"
      , TestCase $ assertFails pattern' "-'a'"
      , TestCase $ assertFails pattern' "-(1)"
      , TestCase $ assertFails pattern' "--1"
      , TestCase $ assertFails pattern' "-0b102"
      ]

   -- the pattern parser must leave `->` alone
   , TestLabel "an arrow after patterns is not a minus" $ TestList
      [ TestCase $ assertParses expr ".\\x -> x" $
         ExpLambda info (Lambda (params [PatVar info (Ident "x")]) (ExpVar info Nothing (Ident "x")))
      , TestCase $ assertParses expr "match x with Some y -> y, -1 -> -2" $
         ExpMatch info (Match
            (ExpVar info Nothing (Ident "x"))
            [ MatchWing
               (PatCon info (Ident "Some") [PatVar info (Ident "y")])
               (ExpVar info Nothing (Ident "y"))
            , MatchWing
               (PatLit info (LitInt (int (-1))))
               (ExpLit info (LitInt (int (-2))))
            ]
            False)
      ]

   , TestLabel "suffixed literals as arguments" $ TestCase $
      assertParses expr "f 1ul 0xff_ub" $
         ExpApp info
            (ExpApp info
               (ExpVar info Nothing (Ident "f"))
               (ExpLit info (LitInt (suffixed ULong 1))))
            (ExpLit info (LitInt (suffixed UByte 255)))

   , TestLabel "a literal pattern" $ TestCase $
      assertParses pattern' "0x10_l" $
         PatLit info (LitInt (suffixed Long 16))

   -- without the check each of these would silently become two arguments
   , TestLabel "text stuck to a number is not another argument" $ TestList $
      map (expressionFailure . ("g " <>))
         [ "12abc"
         , "0xffu"
         , "5ux"
         , "5_"
         , "0b102"
         , "0B1"
         , "0o78"
         , "1b2"
         , "1Some"
         , "1.5x"
         , "1.5_"
         , "1.5fx"
         , "1.5f2"
         , "1e5x"
         , "10f"
         , "1ex"
         , "t.0abc"
         , "t.0_"
         ]

   , TestLabel "text stuck to a literal pattern" $ TestCase $
      assertFails pattern' "Some 0b102"

   , TestLabel "punctuation may follow a number" $ TestCase $
      assertParses expr "(1ul,2.5,3.5f)" $
         ExpTuple info
            [ ExpLit info (LitInt (suffixed ULong 1))
            , ExpLit info (LitDouble 2.5)
            , ExpLit info (LitFloat 3.5)
            ]

   , TestLabel "an operator may follow a number" $ TestCase $
      assertParses expr "1+2" $
         ExpApp info
            (ExpApp info
               (ExpVar info Nothing (Ident "opAdd"))
               (ExpLit info (LitInt (int 1))))
            (ExpLit info (LitInt (int 2)))
   ]

-- | @opNeg@ applied to an expression.
negated :: Expr Parsed -> Expr Parsed
negated = ExpApp info (ExpVar info Nothing (Ident "opNeg"))

-- | A variable minus an integer.
subtraction :: Text -> IntLiteral -> Expr Parsed
subtraction variable number =
   let operator = ExpVar info Nothing (Ident "opSub")
       left = ExpVar info Nothing (Ident variable)
   in ExpApp info (ExpApp info operator left) (ExpLit info (LitInt number))

expressionFailure :: Text -> Test
expressionFailure input =
   TestLabel (show input) $ TestCase $ assertFails expr input

-- | One test per input, labelled with it.
integerCases :: [(Text, IntLiteral)] -> Test
integerCases cases = TestList (map integerCase cases)

integerCase :: (Text, IntLiteral) -> Test
integerCase (input, expected) =
   TestLabel (show input) $ TestCase $ assertParses intLiteral input expected

integerFailure :: Text -> Test
integerFailure input =
   TestLabel (show input) $ TestCase $ assertFails intLiteral input

testLocation :: Location
testLocation = Location (initialPos "<test>") 0 0

loc :: a -> Located a
loc = Located testLocation

-- | The info of a parsed node. Parsed values compare equal whatever their location.
info :: Parsed
info = ParsedInfo testLocation

-- | Lambda parameters without `*`.
params :: [Pattern Parsed] -> [LambdaParam Parsed]
params = map (LambdaParam Read)

-- | An unsuffixed integer literal.
int :: Integer -> IntLiteral
int = suffixed Int

suffixed :: IntKind -> Integer -> IntLiteral
suffixed kind value = IntLiteral { kind = kind, value = value }

assertParses 
   :: (Eq a, Show a)
   => Parser a
   -> Text
   -> a
   -> Assertion
assertParses p input expected =
   case runParser (p <* eof) "<test>" input of
      Left e ->
         assertFailure $
            "Expected success, got error:\n" <> errorBundlePretty e

      Right found ->
         unless (found == expected) $
            assertFailure $
               "Parsed value mismatch:\n" <>
               "   expected: " <> show expected <> "\n" <>
               "   found:    " <> show found

-- | Like `assertParses`, but first overwrites the `Location` fields that the
-- parser records (and that derived `Eq` compares) with `testLocation`.
assertParsesIgnoringLocations
   :: (Eq a, Show a)
   => (a -> a)
   -> Parser a
   -> Text
   -> a
   -> Assertion
assertParsesIgnoringLocations setLocations p = assertParses (setLocations <$> p)

-- The `withTestLocation...` functions below return their argument with every
-- `Location` the parser recorded replaced by `testLocation`, so that expected
-- values do not need to know exact source positions.
withTestLocationFunc :: Func Parsed -> Func Parsed
withTestLocationFunc = \case
   FnDef (FuncDef _ modifiers name args results) ->
      FnDef (FuncDef testLocation modifiers name (map withTestLocationNode args) (map withTestLocationNode results))
   FnImpl (FuncImpl _ name args body) ->
      FnImpl (FuncImpl testLocation name args body)

-- | A located node at `testLocation`.
withTestLocationNode :: Located a -> Located a
withTestLocationNode located' = Located testLocation located'.node

-- | An unmarked parameter or result, as written without `*`.
readArg :: Located Type -> Located MarkedType
readArg = fmap readOnly

withTestLocationTypeDef :: TypeDef -> TypeDef
withTestLocationTypeDef (TypeDef _ modifiers name generics ctors) =
   TypeDef testLocation modifiers name generics (map withTestLocationCtor ctors)

withTestLocationCtor :: Ctor -> Ctor
withTestLocationCtor (Ctor _ name payload) = Ctor testLocation name payload

withTestLocationExtern :: Extern -> Extern
withTestLocationExtern = \case
   ExtFunc (ExternFunc _ modifiers name args results) ->
      ExtFunc (ExternFunc testLocation modifiers name (map withTestLocationNode args) (map withTestLocationNode results))
   ExtType (ExternType _ modifiers name generics) ->
      ExtType (ExternType testLocation modifiers name generics)

withTestLocationModuleDef :: ModuleDef -> ModuleDef
withTestLocationModuleDef (ModuleDef _ name export) = ModuleDef testLocation name export

withTestLocationSystem :: System Parsed -> System Parsed
withTestLocationSystem = \case
   SysDef (SystemDef _ modifiers name entities retType resources) ->
      SysDef (SystemDef testLocation modifiers name entities retType resources)
   SysImpl (SystemImpl _ name entities with body) ->
      SysImpl (SystemImpl testLocation name entities with body)

withTestLocationStmt :: Stmt Parsed -> Stmt Parsed
withTestLocationStmt = \case
   StmtTypeDef typeDef' -> StmtTypeDef (withTestLocationTypeDef typeDef')
   StmtFunc func'       -> StmtFunc (withTestLocationFunc func')
   StmtExtern extern'   -> StmtExtern (withTestLocationExtern extern')
   StmtSystem system'   -> StmtSystem (withTestLocationSystem system')

withTestLocationProgram :: Program Parsed -> Program Parsed
withTestLocationProgram (Program moduleDef' imports stmts src) =
   Program (withTestLocationModuleDef moduleDef') imports (map withTestLocationStmt stmts) src

assertFails :: Parser a -> Text -> Assertion
assertFails p input =
   case runParser (p <* eof) "<test>" input of
      Right _ -> assertFailure "Expected failure, but parsing succeeded"
      Left _  -> pure ()

-- | `program` yields a `Text -> Program Parsed` waiting on the source text to
-- fill in `progSource`; feed it back the same source that's given to
-- `assertParses` so the produced `Program` can be compared directly.
assertParsesProgram :: Text -> Program Parsed -> Assertion
assertParsesProgram input =
   assertParses (fmap (withTestLocationProgram . ($ input)) program) input