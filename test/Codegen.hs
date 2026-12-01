{-# LANGUAGE OverloadedStrings #-}
module Codegen where

import Test.HUnit

import Xast.Codegen.C.Pretty (prettyExpr)
import Xast.Codegen.C.Types (CExpr (..))

tests :: Test
tests = TestList
   [ TestLabel "an integer is printed as is" $ TestCase $
      assertPrints (CIntLit 42) "42"

   , TestLabel "a negative integer is printed as is" $ TestCase $
      assertPrints (CIntLit (-128)) "-128"

   , TestLabel "the lowest 32-bit integer is printed as is" $ TestCase $
      assertPrints (CIntLit (-2147483648)) "-2147483648"

   -- 9223372036854775808 fits no signed C type
   , TestLabel "the lowest 64-bit integer is a subtraction" $ TestCase $
      assertPrints (CIntLit (-9223372036854775808)) "(-9223372036854775807LL - 1)"

   , TestLabel "the highest signed 64-bit integer is printed as is" $ TestCase $
      assertPrints (CIntLit 9223372036854775807) "9223372036854775807"

   -- without the suffix C takes a number for a signed one
   , TestLabel "an integer too big for a signed type is unsigned" $ TestList
      [ TestCase $ assertPrints (CIntLit 9223372036854775808) "9223372036854775808ULL"
      , TestCase $ assertPrints (CIntLit 18446744073709551615) "18446744073709551615ULL"
      ]
   ]

assertPrints :: CExpr -> String -> Assertion
assertPrints expression expected =
   assertEqual "C source" expected (show (prettyExpr expression))
