{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
module Codegen where

import qualified Data.Text as T
import qualified SemAnalyzer as Analyzer

import Data.Text (Text)

import Test.HUnit

import Xast.Codegen.C.Pass (tagStorage)
import Xast.Codegen.C.Pretty (prettyEnumDef, prettyExpr, prettyProgram)
import Xast.Codegen.C.Types (CEnumDefinition (..), CExpr (..), CProgram (..), CType (..))
import Xast.Pipeline (Generated (..), generate)

tests :: Test
tests = TestList
   [ TestLabel "Systems" systemTests
   , TestLabel "an integer is printed as is" $ TestCase $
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

systemTests :: Test
systemTests = TestList
   [ TestLabel "a system takes the iterator of Flecs" $ TestCase $
      assertSystemHas "void T_Step(ecs_iter_t* it)"

   , TestLabel "a system runs its body for every entity of the table" $ TestCase $
      assertSystemHas "for (int32_t i = 0; i < (*it).count; i++) {"

   , TestLabel "the fields of the table are taken once, before the loop" $ TestCase $ do
      source <- systemSource
      let beforeLoop = fst (T.breakOn "for (" source)
      assertBool "Pos is not taken before the loop" ("T_Pos* _f0 = ecs_field(it, T_Pos, 0);" `T.isInfixOf` beforeLoop)
      assertBool "Velocity is not taken before the loop" ("T_Velocity* _f1 = ecs_field(it, T_Velocity, 1);" `T.isInfixOf` beforeLoop)

   , TestLabel "each binding points at the current entity" $ TestCase $ do
      assertSystemHas "T_Pos* _b0 = _f0 + i;"
      assertSystemHas "T_Velocity* _b1 = _f1 + i;"

   , TestLabel "a system does not return from inside the loop" $ TestCase $ do
      source <- systemSource
      assertBool "a return in the system" (not ("return" `T.isInfixOf` snd (T.breakOn "void T_Step(ecs_iter_t* it) {" source)))

   , TestLabel "a system of singletons runs its body once, without a loop" $ TestCase $ do
      source <- sourceOf
         [ "@Singleton @Pod type Gravity = Gravity { g : Int };"
         , "system Count | *Gravity -> Gravity;"
         , "system Count | gravity = gravity { g = gravity.g + 1 };"
         ]
      assertBool "the singleton is not taken" ("T_Gravity* _b0 = ecs_field(it, T_Gravity, 0);" `T.isInfixOf` source)
      assertBool "a loop over the entities" (not ("for (" `T.isInfixOf` source))
   ]

-- | A system that reads one component and writes another.
systemDeclarations :: [Text]
systemDeclarations =
   [ "@Pod type Pos = Pos { x : Int, y : Int };"
   , "@Pod type Velocity = Velocity { vx : Int, vy : Int };"
   , "system Step #(Pos, Velocity) -> Pos;"
   , "system Step pos vel = Pos { x = pos.x + vel.vx, y = pos.y + vel.vy };"
   ]

-- | The C of module @T@ with the system.
systemSource :: IO Text
systemSource = sourceOf systemDeclarations

-- | The C of module @T@ with the declarations.
sourceOf :: [Text] -> IO Text
sourceOf declarations = Analyzer.analyze (Analyzer.inModule declarations) >>= \case
   Left errors    -> assertFailure ("unexpected errors: " <> show errors)
   Right analysis ->
      let programs = (generate analysis).programs
      in case filter (\program -> program.path == "src/T.h") programs of
         [program] -> pure (T.pack (show (prettyProgram program)))
         _         -> assertFailure ("no module T in " <> show (map (.path) programs))

assertSystemHas :: Text -> Assertion
assertSystemHas expected = do
   source <- systemSource
   assertBool ("no `" <> T.unpack expected <> "` in\n" <> T.unpack source) (expected `T.isInfixOf` source)

assertPrints :: CExpr -> String -> Assertion
assertPrints expression expected =
   assertEqual "C source" expected (show (prettyExpr expression))
