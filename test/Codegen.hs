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
   , TestLabel "Registration" registrationTests
   , TestLabel "Intrinsics" intrinsicTests
   , TestLabel "Creation" creationTests
   , TestLabel "Panics" panicTests
   , TestLabel "New entities" spawnTests
   , TestLabel "Deleted entities" despawnTests
   , TestLabel "Linkage" linkageTests
   , TestLabel "a type that nothing decides becomes ()" $ TestCase $ do
      source <- generatedFileOf "src/T.h" $ Analyzer.inModuleWithOption
         [ "fn isEmpty (Option a) -> Bool;"
         , "fn isEmpty opt = match opt with Some _ -> False, _ -> True;"
         , "fn f () -> Bool;"
         , "fn f = isEmpty None;"
         ]
      assertHas source "T_isEmpty__tup0_("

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

   , TestLabel "a system of resources runs its body once, without a loop" $ TestCase $ do
      source <- sourceOf
         [ "@Resource @Pod type Gravity = Gravity { g : Int };"
         , "system Count with *Gravity -> Gravity;"
         , "system Count with gravity = gravity { g = gravity.g + 1 };"
         ]
      assertBool "the resource is not taken" ("T_Gravity* _b0 = ecs_field(it, T_Gravity, 0);" `T.isInfixOf` source)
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
sourceOf = generatedFile "src/T.h"

-- | One generated file of module @T@ with the declarations, e.g. @xast_register.h@.
generatedFile :: FilePath -> [Text] -> IO Text
generatedFile path declarations = generatedFileOf path (Analyzer.inModule declarations)

-- | One generated file of the modules.
generatedFileOf :: FilePath -> [Text] -> IO Text
generatedFileOf path sources = Analyzer.analyze sources >>= \case
   Left errors    -> assertFailure ("unexpected errors: " <> show errors)
   Right analysis ->
      let programs = (generate analysis).programs
      in case filter (\program -> program.path == path) programs of
         [program] -> pure (T.pack (show (prettyProgram program)))
         _         -> assertFailure ("no " <> path <> " in " <> show (map (.path) programs))

registrationTests :: Test
registrationTests = TestList
   [ TestLabel "a tag is declared in the registration, not with the types" $ TestCase $ do
      types <- generatedFile "xast_types.h" registeredDeclarations
      assertBool "a tag among the types" (not ("ECS_TAG" `T.isInfixOf` types))
      assertRegistrationHas "ECS_TAG_DECLARE(T_Enemy);"
      assertRegistrationHas "ECS_TAG_DEFINE(world, T_Enemy);"

   , TestLabel "a component of a query is declared and defined" $ TestCase $ do
      assertRegistrationHas "ECS_COMPONENT_DECLARE(T_Pos);"
      assertRegistrationHas "ECS_COMPONENT_DEFINE(world, T_Pos);"

   , TestLabel "a singleton gets the trait, by its id or its name" $ TestCase $ do
      assertRegistrationHas "ecs_add_id(world, ecs_id(T_Gravity), EcsSingleton);"
      assertRegistrationHas "ecs_add_id(world, T_Console, EcsSingleton);"

   , TestLabel "the terms of a system follow its bindings" $ TestCase $
      assertRegistrationHas ".query.terms = { { .id = ecs_id(T_Pos) }, { .id = T_Enemy }, { .id = T_Console }, { .id = ecs_id(T_Gravity) },"

   , TestLabel "a system tells Flecs the resources it uses" $ TestCase $ do
      assertRegistrationHas "{ .id = T_Console, .src.id = EcsIsEntity, .inout = EcsIn }"
      assertRegistrationHas "{ .id = ecs_id(T_Gravity), .src.id = EcsIsEntity, .inout = EcsIn } }"

   , TestLabel "a system runs every frame" $ TestCase $
      assertRegistrationHas ".name = \"T_Fall\", .add = ecs_ids(ecs_dependson(EcsOnUpdate))"

   , TestLabel "a permanent resource is not registered and has no term" $ TestCase $ do
      source <- generatedFile "xast_register.h"
         [ "@Pod type Pos = Pos { x : Int };"
         , "@Resource @Permanent type Out = Out;"
         , "system Print #(Pos) with *Out -> (Pos, Out);"
         , "system Print pos with out = (pos, out);"
         ]
      assertBool "Out in the registration" (not ("T_Out" `T.isInfixOf` source))
      assertBool "Pos is not a term" (".query.terms = { { .id = ecs_id(T_Pos) } }" `T.isInfixOf` T.unwords (T.words source))

   , TestLabel "the registration includes the modules of its systems" $ TestCase $
      assertRegistrationHas "#include \"src/T.h\""
   ]

creationTests :: Test
creationTests = TestList
   [ TestLabel "a created resource is set in the world" $ TestCase $ do
      source <- sourceOf creatingDeclarations
      assertHas source "ecs_singleton_set_ptr((*it).world, T_Gravity, &"
      assertHas source "ecs_add_id((*it).world, T_Quit, T_Quit);"

   , TestLabel "the module refers to the ids of what it creates" $ TestCase $ do
      source <- sourceOf creatingDeclarations
      assertHas source "extern ECS_COMPONENT_DECLARE(T_Gravity);"
      assertHas source "extern ECS_TAG_DECLARE(T_Quit);"

   , TestLabel "a created singleton is registered as a singleton" $ TestCase $ do
      source <- generatedFile "xast_register.h" creatingDeclarations
      assertHas source "ECS_COMPONENT_DEFINE(world, T_Gravity);"
      assertHas source "ecs_add_id(world, ecs_id(T_Gravity), EcsSingleton);"
      assertHas source "ECS_TAG_DEFINE(world, T_Quit);"

   , TestLabel "a system that only creates queries nothing" $ TestCase $ do
      source <- generatedFile "xast_register.h" creatingDeclarations
      let flat = T.unwords (T.words source)
      assertEqual "terms without a source" (T.count "{ .id =" flat) (T.count ".src.id = EcsIsEntity" flat)

   , TestLabel "a system tells Flecs what it creates" $ TestCase $ do
      source <- generatedFile "xast_register.h" creatingDeclarations
      let flat = T.unwords (T.words source)
      assertHas flat "{ .id = ecs_id(T_Gravity), .src.id = EcsIsEntity, .inout = EcsOut }"
      assertHas flat "{ .id = T_Quit, .src.id = EcsIsEntity, .inout = EcsOut }"

   , TestLabel "a system tells Flecs what it removes, after what it uses" $ TestCase $ do
      source <- generatedFileOf "xast_register.h" (Analyzer.inModuleWithOption optionalDeclarations)
      let flat = T.unwords (T.words source)
      assertHas flat (T.unwords
         [ "{ .id = ecs_id(T_Gravity), .src.id = EcsIsEntity, .inout = EcsIn },"
         , "{ .id = T_Paused, .src.id = EcsIsEntity, .inout = EcsIn },"
         , "{ .id = ecs_id(T_Gravity), .src.id = EcsIsEntity, .inout = EcsOut },"
         , "{ .id = T_Paused, .src.id = EcsIsEntity, .inout = EcsOut } }"
         ])

   , TestLabel "None of a `*` slot removes the resource, Some writes it" $ TestCase $ do
      source <- generatedFileOf "src/T.h" (Analyzer.inModuleWithOption optionalDeclarations)
      assertHas source "ecs_remove_id((*it).world, ecs_id(T_Gravity), ecs_id(T_Gravity));"
      assertHas source "*_b0 = "

   , TestLabel "a resource without data is removed by its own id" $ TestCase $ do
      source <- generatedFileOf "src/T.h" (Analyzer.inModuleWithOption optionalDeclarations)
      assertHas source "ecs_remove_id((*it).world, T_Paused, T_Paused);"

   , TestLabel "Some of a created resource sets it" $ TestCase $ do
      source <- generatedFileOf "src/T.h" (Analyzer.inModuleWithOption optionalDeclarations)
      assertHas source "ecs_singleton_set_ptr((*it).world, T_Score, &"

   , TestLabel "the module refers to the ids of what it removes or may create" $ TestCase $ do
      source <- generatedFileOf "src/T.h" (Analyzer.inModuleWithOption optionalDeclarations)
      assertHas source "extern ECS_COMPONENT_DECLARE(T_Gravity);"
      assertHas source "extern ECS_TAG_DECLARE(T_Paused);"
      assertHas source "extern ECS_COMPONENT_DECLARE(T_Score);"
   ]

-- | Systems whose slots are an @Option@: one may remove its resource, one creates a resource or not.
optionalDeclarations :: [Text]
optionalDeclarations =
   [ "@Resource"
   , "@Pod"
   , "type Gravity = Gravity { g : Int };"
   , "@Resource"
   , "type Paused = Paused;"
   , "@Resource"
   , "@Pod"
   , "type Score = Score { points : Int };"
   , "system Clean with *Gravity, *Paused -> (Option Gravity, Option Paused);"
   , "system Clean with gravity paused = (if gravity.g == 0 then None else Some gravity, None);"
   , "system Setup -> Option Score;"
   , "system Setup = Some (Score { points = 1 });"
   ]

spawnTests :: Test
spawnTests = TestList
   [ TestLabel "a new entity is created through the stage of the system" $ TestCase $ do
      source <- spawningSource "src/T.h"
      assertHas source "ecs_entity_t"
      assertHas source " = ecs_new((*it).world);"

   , TestLabel "each component is set by its id, and a tag is added" $ TestCase $ do
      source <- spawningSource "src/T.h"
      assertHas source "ecs_set_id((*it).world, "
      assertHas source "ecs_id(T_Pos), sizeof(T_Pos), &"
      assertHas source "ecs_add_id((*it).world, "
      assertHas source ", T_Enemy);"

   , TestLabel "the module refers to the ids of what it spawns" $ TestCase $ do
      source <- spawningSource "src/T.h"
      assertHas source "extern ECS_COMPONENT_DECLARE(T_Pos);"
      assertHas source "extern ECS_TAG_DECLARE(T_Enemy);"

   , TestLabel "a component that is only spawned is registered" $ TestCase $ do
      source <- spawningSource "xast_register.h"
      assertHas source "ECS_COMPONENT_DEFINE(world, T_Pos);"

   , TestLabel "a function takes the commands as the stage" $ TestCase $ do
      source <- spawningSource "src/T.h"
      assertHas source "ecs_world_t* T_spawnAt(int32_t "
      assertHas source ", ecs_world_t* "

   , TestLabel "a system tells Flecs what it spawns, also in a function it calls" $ TestCase $ do
      source <- generatedFileOf "xast_register.h" $ Analyzer.inModuleWithEcs $ Analyzer.ecsTypes ++
         [ "fn spawnVel (Int, *Commands) -> *Commands;"
         , "fn spawnVel dx commands = let (after, _) = spawn (Vel dx) commands in after;"
         , "system Make with *Commands -> Commands;"
         , "system Make with commands = spawnVel 1 commands;"
         ]
      assertHas (T.unwords (T.words source)) "{ .id = ecs_id(T_Vel), .src.id = EcsIsEntity, .inout = EcsOut }"

   , TestLabel "the entity of the loop is read from the table, with no term" $ TestCase $ do
      let sources = Analyzer.inModuleWithEcs $ Analyzer.ecsTypes ++
            [ "@Pod type Owner = Owner { of : Entity };"
            , "system Claim #(Entity, Owner) -> Owner;"
            , "system Claim entity owner = Owner { of = entity };"
            ]
      source <- generatedFileOf "src/T.h" sources
      registration <- generatedFileOf "xast_register.h" sources
      assertHas source "(*it).entities[i]"
      assertHas (T.unwords (T.words registration)) ".query.terms = { { .id = ecs_id(T_Owner) } }"
   ]

despawnTests :: Test
despawnTests = TestList
   [ TestLabel "an entity is deleted through the stage" $ TestCase $ do
      source <- despawningSource "src/T.h"
      assertHas source "ecs_delete("

   , TestLabel "a system that despawns, also in a function it calls, lets Flecs merge before the next one" $ TestCase $ do
      source <- despawningSource "xast_register.h"
      assertHas (T.unwords (T.words source)) "{ .id = EcsWildcard, .src.id = EcsIsEntity, .inout = EcsOut }"

   , TestLabel "a system that only spawns changes no other component" $ TestCase $ do
      source <- spawningSource "xast_register.h"
      assertBool "a wildcard term without despawn" (not ("EcsWildcard" `T.isInfixOf` source))
   ]

-- | A file generated for a system that deletes its entities through a function.
despawningSource :: FilePath -> IO Text
despawningSource path = generatedFileOf path $ Analyzer.inModuleWithEcs $ Analyzer.ecsTypes ++
   [ "fn kill (Entity, *Commands) -> *Commands;"
   , "fn kill entity commands = despawn entity commands;"
   , "system Kill #(Entity, Pos) with *Commands -> ((), Commands);"
   , "system Kill entity pos with commands = ((), kill entity commands);"
   ]

linkageTests :: Test
linkageTests = TestList
   [ TestLabel "a function and a system are seen only in their translation unit" $ TestCase $ do
      source <- sourceOf linkageDeclarations
      assertHas source "static int32_t T_double(int32_t "
      assertHas source "static void T_Move(ecs_iter_t* it)"

   , TestLabel "an @Inline function is a hint to inline its calls" $ TestCase $ do
      source <- sourceOf linkageDeclarations
      assertHas source "static inline int32_t T_next(int32_t "
   ]

linkageDeclarations :: [Text]
linkageDeclarations =
   [ "@Pod type Pos = Pos { x : Int };"
   , "fn double (Int) -> Int;"
   , "fn double x = x + x;"
   , "@Inline"
   , "fn next (Int) -> Int;"
   , "fn next x = x + 1;"
   , "system Move #(Pos) -> Pos;"
   , "system Move pos = Pos { x = next (double pos.x) };"
   ]

-- | A file generated for a function and a system that create entities.
spawningSource :: FilePath -> IO Text
spawningSource path = generatedFileOf path $ Analyzer.inModuleWithEcs $ Analyzer.ecsTypes ++
   [ "fn spawnAt (Int, *Commands) -> *Commands;"
   , "fn spawnAt x commands = let (after, _) = spawn (Pos x) commands in after;"
   , "system Make with *Commands -> Commands;"
   , "system Make with commands = let (after, _) = spawn (Pos 2, Vel 3, Enemy) commands in spawnAt 1 after;"
   ]

panicTests :: Test
panicTests = TestList
   [ TestLabel "a match every value takes is checked where it is written" $ TestCase $ do
      source <- sourceOf shapeDeclarations
      assertHas source "XAST_UNREACHABLE(\"<test>\", 8, 13);"

   , TestLabel "a match the compiler builds has no check" $ TestCase $ do
      source <- sourceOf choiceDeclarations
      assertHas source "__builtin_unreachable();"
      assertBool "a check" (not ("XAST_UNREACHABLE" `T.isInfixOf` source))

   , TestLabel "error prints its message and the place of the call" $ TestCase $ do
      source <- sourceOf errorDeclarations
      assertHas source "xast_panic(\"too big\", \"<test>\", 9, 29);"

   , TestLabel "the result of error is declared after the panic, without a value" $ TestCase $ do
      source <- sourceOf errorDeclarations
      assertHas source "xast_panic(\"too big\", \"<test>\", 9, 29);\n            int32_t "

   , TestLabel "the runtime is in the header every file includes" $ TestCase $ do
      types <- generatedFile "xast_types.h" shapeDeclarations
      assertHas types "_Noreturn __attribute__((cold)) static inline void xast_panic("
      assertHas types "#ifdef NDEBUG\n#define XAST_UNREACHABLE(file, line, column) __builtin_unreachable()"
   ]

-- | @error@ at line 9, column 29 of module @T@.
errorDeclarations :: [Text]
errorDeclarations =
   [ "extern type String;"
   , "@Intrinsic extern fn error (String) -> a;"
   , "fn check (Int) -> Int;"
   , "fn check n = if n == 3 then error \"too big\" else n;"
   ]

-- | A match on every constructor, at line 8 of module @T@.
shapeDeclarations :: [Text]
shapeDeclarations =
   [ "type Shape = Circle Int | Square Int | Dot;"
   , "fn area (Shape) -> Int;"
   , "fn area s = match s with"
   , "   Circle r -> r,"
   , "   Square a -> a,"
   , "   Dot -> 0;"
   ]

-- | An @if@, which the compiler builds as a match on Bool.
choiceDeclarations :: [Text]
choiceDeclarations =
   [ "fn pick (Int) -> Int;"
   , "fn pick n = if n == 0 then 1 else 2;"
   ]

-- | A system that creates a resource with data and one without.
creatingDeclarations :: [Text]
creatingDeclarations =
   [ "@Resource"
   , "@Pod"
   , "type Gravity = Gravity { g : Int };"
   , "@Resource"
   , "type Quit = Quit;"
   , "system Setup -> (Gravity, Quit);"
   , "system Setup = (Gravity { g = 1 }, Quit);"
   ]

intrinsicTests :: Test
intrinsicTests = TestList
   [ TestLabel "printInt takes the number only, as the console is zero-sized" $ TestCase $ do
      types <- generatedFile "xast_types.h" printingDeclarations
      assertHas types "static inline void T_printInt(int32_t _a0) {"
      assertHas types "printf(\"%d\\n\", _a0);"

   , TestLabel "a call of printInt passes the number only" $ TestCase $ do
      source <- sourceOf printingDeclarations
      assertHas source "T_printInt(t1);"

   , TestLabel "min, max and clamp choose by comparing their parameters" $ TestCase $ do
      types <- choosingFile
      assertHas types "return (_a0 < _a1) ? _a0 : _a1;"
      assertHas types "return (_a0 > _a1) ? _a0 : _a1;"
      assertHas types "return (_a2 < _a0) ? _a0 : ((_a2 > _a1) ? _a1 : _a2);"

   , TestLabel "abs negates a signed number below zero" $ TestCase $ do
      types <- choosingFile
      assertHas types "int32_t T_abs_Std_Num_Int(int32_t _a0) {\n    return (_a0 < 0) ? -_a0 : _a0;"

   , TestLabel "an unsigned number is its own absolute value" $ TestCase $ do
      types <- choosingFile
      assertHas types "uint32_t T_abs_Std_Num_UInt(uint32_t _a0) {\n    return _a0;"

   , TestLabel "a string literal escapes quotes, backslashes and new lines" $ TestCase $
      assertPrints (CStringLit "a\"b\\c\n") "\"a\\\"b\\\\c\\n\""
   ]

-- | The intrinsics generated for 'choosingDeclarations'.
choosingFile :: IO Text
choosingFile = generatedFileOf "xast_types.h" (Analyzer.inModuleWithStdTypes choosingDeclarations)

-- | @min@, @max@, @abs@ and @clamp@ on a signed and an unsigned number.
choosingDeclarations :: [Text]
choosingDeclarations =
   [ "@Intrinsic extern fn min (number, number) -> number;"
   , "@Intrinsic extern fn max (number, number) -> number;"
   , "@Intrinsic extern fn abs (number) -> number;"
   , "@Intrinsic extern fn clamp (number, number, number) -> number;"
   , "fn limits (Int, Int) -> Int;"
   , "fn limits a b = clamp (min a b) (max a b) (abs a);"
   , "fn magnitude (UInt) -> UInt;"
   , "fn magnitude n = abs n;"
   ]

-- | A system that prints a field of a resource through a permanent console.
printingDeclarations :: [Text]
printingDeclarations =
   [ "@Resource"
   , "@Permanent"
   , "type Console = Console;"
   , "@Resource"
   , "@Pod"
   , "type Counter = Counter { n : Int };"
   , "@Intrinsic"
   , "extern fn printInt (Int, *Console) -> *Console;"
   , "system Print with *Console, Counter -> Console;"
   , "system Print with console counter = printInt counter.n console;"
   ]

assertHas :: Text -> Text -> Assertion
assertHas source expected =
   assertBool ("no `" <> T.unpack expected <> "` in\n" <> T.unpack source) (expected `T.isInfixOf` source)

-- | A component, a tag, and resources with and without data.
registeredDeclarations :: [Text]
registeredDeclarations =
   [ "@Pod type Pos = Pos { x : Int };"
   , "@Tag type Enemy = Enemy;"
   , "@Resource type Console = Console;"
   , "@Resource @Pod type Gravity = Gravity { g : Int };"
   , "system Fall #(Pos, Enemy) with *Console, Gravity -> (Pos, Console);"
   , "system Fall pos enemy with console gravity = (Pos { x = pos.x + gravity.g }, console);"
   ]

assertRegistrationHas :: Text -> Assertion
assertRegistrationHas expected = do
   source <- generatedFile "xast_register.h" registeredDeclarations
   let flat = T.unwords (T.words source)
   assertBool ("no `" <> T.unpack expected <> "` in\n" <> T.unpack source) (expected `T.isInfixOf` flat)

assertSystemHas :: Text -> Assertion
assertSystemHas expected = do
   source <- systemSource
   assertBool ("no `" <> T.unpack expected <> "` in\n" <> T.unpack source) (expected `T.isInfixOf` source)

assertPrints :: CExpr -> String -> Assertion
assertPrints expression expected =
   assertEqual "C source" expected (show (prettyExpr expression))
