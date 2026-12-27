{-# LANGUAGE OverloadedStrings #-}
module Codegen where

import Test.HUnit

import Xast.Codegen.C.Pass (tagStorage)
import Xast.Codegen.C.Pretty (prettyEnumDef, prettyExpr)
import Xast.Codegen.C.Types (CEnumDefinition (..), CExpr (..), CType (..))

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

   , TestLabel "a tag is kept in the smallest unsigned integer that holds it" $ TestList
      [ TestCase $ assertEqual "256 tags" "CUByte" (show (tagStorage 256))
      , TestCase $ assertEqual "257 tags" "CUShort" (show (tagStorage 257))
      , TestCase $ assertEqual "65536 tags" "CUShort" (show (tagStorage 65536))
      , TestCase $ assertEqual "65537 tags" "CUInt" (show (tagStorage 65537))
      ]

   , TestLabel "an enum is an integer type and constants, not a C enum type" $ TestCase $
      assertEqual "C source"
         "typedef uint8_t Dir;\nenum {\n    Dir_North,\n    Dir_South,\n};"
         (show (prettyEnumDef CEnumDefinition { name = "Dir", storage = CUByte, variants = ["Dir_North", "Dir_South"] }))
   ]

assertPrints :: CExpr -> String -> Assertion
assertPrints expression expected =
   assertEqual "C source" expected (show (prettyExpr expression))
