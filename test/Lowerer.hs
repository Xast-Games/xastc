{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
module Lowerer where

import qualified Data.Text as T
import qualified SemAnalyzer as Analyzer

import Data.List (group)
import Data.Text (Text)

import Test.HUnit

import Xast.AST (BindingAccess (..), Ident (..), Type (..))
import Xast.Lowerer.EraseZero (EraseResult (..), eraseZeroSized)
import Xast.Lowerer.InPlace (allInstructs)
import Xast.Lowerer.Pass (lowerPrograms)
import Xast.Lowerer.Types
import Xast.SemAnalyzer.Types (AnalysisResult)
import Xast.Utils.Generic ((|>))

tests :: Test
tests = TestList
   [ TestLabel "Tuples" tupleTests
   , TestLabel "Conditions" conditionTests
   , TestLabel "Fields" fieldTests
   , TestLabel "Records" recordTests
   , TestLabel "Tuples with zero-sized elements" zeroSizedElementTests
   , TestLabel "Systems" systemTests
   , TestLabel "Writes in place" inPlaceTests
   , TestLabel "Errors" errorTests
   , TestLabel "Calls" callTests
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

conditionTests :: Test
conditionTests = TestList
   [ named "an if is one match on the condition" $ assertCounts
         [ "fn pick (Bool, Int, Int) -> Int;"
         , "fn pick c a b = if c then a else b;"
         ]
         "T_pick" InstructionCounts { constructs = 0, fields = 0, matches = 1 }

   , named "the branches of an if are lowered inside the match" $ assertTopLevelCalls
         [ "fn choose (Bool, Int) -> Bool;"
         , "fn choose c a = if c then opEq a 0 else opEq a 1;"
         ]
         "T_choose" 0

   , named "the right operand of && is lowered inside the match" $ do
         assertCounts shortCircuitDeclarations "T_both"
            InstructionCounts { constructs = 0, fields = 0, matches = 1 }
         assertTopLevelCalls shortCircuitDeclarations "T_both" 1

   , named "the right operand of || is lowered inside the match" $ do
         assertCounts shortCircuitDeclarations "T_either"
            InstructionCounts { constructs = 0, fields = 0, matches = 1 }
         assertTopLevelCalls shortCircuitDeclarations "T_either" 1

   , named "an operator that is not a short-circuit one stays a call" $ assertCounts
         [ "fn same (Int, Int) -> Bool;"
         , "fn same a b = opEq a b;"
         ]
         "T_same" InstructionCounts { constructs = 0, fields = 0, matches = 0 }
   ]

fieldTests :: Test
fieldTests = TestList
   [ named "a positional field of a type with one constructor is one field read" $ assertCounts
         [ "@Pod type Pair = Pair Int Flag;"
         , "fn second (Pair) -> Flag;"
         , "fn second p = p.1;"
         ]
         "T_second" InstructionCounts { constructs = 0, fields = 1, matches = 0 }

   , named "a field of a record is one field read" $ assertCounts
         [ "@Pod type Pos = Pos { x : Int, y : Int };"
         , "fn getY (Pos) -> Int;"
         , "fn getY p = p.y;"
         ]
         "T_getY" InstructionCounts { constructs = 0, fields = 1, matches = 0 }

   , named "a field of a generic record is read in its instance" $ assertCounts
         [ "type Box a = Box { item : a };"
         , "fn open (Box Int) -> Int;"
         , "fn open b = b.item;"
         ]
         "T_open" InstructionCounts { constructs = 0, fields = 1, matches = 0 }
   ]

recordTests :: Test
recordTests = TestList
   [ named "a record is built with its fields in declared order" $ do
         build <- lowerFunction (recordPos ++ ["fn build (Int) -> Pos;", "fn build n = Pos { y = n, x = 1 };"]) "T_build"
         assertEqual "the first argument is the constant of x" [True] (firstArgumentIsConstant build)

   , named "an update of a name that is still needed builds a new record" $ do
         let declarations = recordPos ++ ["fn moveX (Pos) -> Pos;", "fn moveX p = p { x = 3 };"]
         assertCounts declarations "T_moveX" InstructionCounts { constructs = 1, fields = 1, matches = 0 }
         moveX <- lowerFunction declarations "T_moveX"
         assertEqual "fields written" [] (writtenFieldNames moveX)

   , named "an update of a name at its last use writes in place" $ do
         let declarations = recordPos ++ ["fn moveX (*Pos) -> *Pos;", "fn moveX p = p { x = 3 };"]
         assertCounts declarations "T_moveX" InstructionCounts { constructs = 0, fields = 0, matches = 0 }
         moveX <- lowerFunction declarations "T_moveX"
         assertEqual "fields written" ["x"] (writtenFieldNames moveX)

   , named "an update in place reads every field before it writes one" $ do
         swap <- lowerFunction (recordPos ++ ["fn swap (*Pos) -> *Pos;", "fn swap p = p { x = p.y, y = p.x };"]) "T_swap"
         assertEqual "fields written" ["x", "y"] (writtenFieldNames swap)
         assertBool "a field is read after a write" (readsBeforeWrites swap)

   , named "an update of a fresh value writes in place" $ do
         fresh <- lowerFunction (recordPos ++ ["fn fresh (Int) -> Pos;", "fn fresh n = (Pos { x = 1, y = n }) { x = 3 };"]) "T_fresh"
         assertEqual "constructions" 1 (length (constructArguments fresh))
         assertEqual "fields written" ["x"] (writtenFieldNames fresh)

   , named "an update of an owned name used later builds a new record" $ do
         keep <- lowerFunction (recordPos ++ ["fn keep (*Pos) -> (Pos, Pos);", "fn keep p = let q = p { x = 3 } in (q, p);"]) "T_keep"
         assertEqual "fields written" [] (writtenFieldNames keep)

   , named "an update of a generic record writes in its instance" $ do
         let declarations =
               [ "type Box a = Box { item : a };"
               , "fn refill (*Box Int) -> *Box Int;"
               , "fn refill b = b { item = 1 };"
               ]
         refill <- lowerFunction declarations "T_refill"
         assertEqual "fields written" ["item"] (writtenFieldNames refill)
   ]

-- | A copyable record of two fields.
recordPos :: [Text]
recordPos = ["@Pod type Pos = Pos { x : Int, y : Int };"]

-- | For every construction: whether its first argument is a constant.
firstArgumentIsConstant :: KirFunction -> [Bool]
firstArgumentIsConstant function =
   [ isConstant args | KirConstruct { args } <- function.body.instructs ]

isConstant :: [KirValue] -> Bool
isConstant = \case
   KirConst _ : _ -> True
   _              -> False

-- | The names of the fields the function overwrites in place.
writtenFieldNames :: KirFunction -> [Text]
writtenFieldNames function =
   [ fieldName.inner | KirStore { dest = DestField { fieldName } } <- function.body.instructs ]

-- | No field is read after the first field is written.
readsBeforeWrites :: KirFunction -> Bool
readsBeforeWrites function =
   let afterFirstWrite = dropWhile (not . isFieldWrite) function.body.instructs
   in not (any isField afterFirstWrite)

isFieldWrite :: KirInstruct -> Bool
isFieldWrite = \case
   KirStore { dest = DestField {} } -> True
   _                                -> False

-- | Both operators, each with a call in the right operand.
shortCircuitDeclarations :: [Text]
shortCircuitDeclarations =
   [ "@Intrinsic"
   , "extern fn opAnd (Bool, Bool) -> Bool;"
   , "@Intrinsic"
   , "extern fn opOr (Bool, Bool) -> Bool;"
   , "fn both (Int, Int) -> Bool;"
   , "fn both a b = opEq a 0 && opEq 10 b;"
   , "fn either (Int, Int) -> Bool;"
   , "fn either a b = opEq a 0 || opEq 10 b;"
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
   function <- lowerFunction declarations name
   assertEqual "instructions" expected (countInstructions function.body.instructs)

-- | The named function has this many calls outside of the branches of its matches.
assertTopLevelCalls
   :: [Text]   -- ^ declarations of module @T@
   -> Text     -- ^ the function, e.g. @T_both@
   -> Int
   -> Assertion
assertTopLevelCalls declarations name expected = do
   function <- lowerFunction declarations name
   let calls = [callee | KirCall { callee } <- function.body.instructs]
   assertEqual "calls outside of branches" expected (length calls)

lowerFunction :: [Text] -> Text -> IO KirFunction
lowerFunction declarations name = do
   functions <- lowerFunctions declarations
   case filter (\function -> function.name.text == name) functions of
      [function] -> pure function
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
   return (concatMap (.functions) kiras)

-- | The lowered program after the zero-sized values were erased from it.
lowerAndErase :: [Text] -> IO EraseResult
lowerAndErase declarations = do
   analysis <- analyzed declarations
   let (kiras, typeDefs, _) = lowerPrograms analysis
   return (eraseZeroSized kiras typeDefs)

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

systemTests :: Test
systemTests = TestList
   [ named "components, then resources" $ do
      system <- lowerSystem fallSystem "T_Fall"
      assertEqual "sources" ["entity", "entity", "resource", "resource"] (map (sourceName . (.bindSrc)) system.bindings)

   , named "written by the result slots" $ do
      system <- lowerSystem fallSystem "T_Fall"
      assertEqual "access" [AccessWrite, AccessWrite, AccessWrite, AccessRead] (map (.bindAccess) system.bindings)

   , named "stores in the order of the result" $ do
      system <- lowerSystem
         [ "system Push #(Pos, Vel) with *Console, Gravity -> ((Vel, Pos), Console);"
         , "system Push pos vel with console gravity = ((Vel 1, Pos 2), Console);"
         ] "T_Push"
      assertEqual "written bindings" [1, 0] (writtenBindings system)

   , named "what a binding already holds is not stored" $ do
      system <- lowerSystem fallSystem "T_Fall"
      assertEqual "written bindings" [] (writtenBindings system)

   , named "one write goes straight to its binding" $ do
      system <- lowerSystem ["system Move #(Pos, Vel) -> Pos;", "system Move pos vel = Pos 1;"] "T_Move"
      assertEqual "written bindings" [0] (writtenBindings system)
      assertEqual "tuple reads" 0 (length (filter isField system.body.instructs))

   , named "a system of resources only" $ do
      system <- lowerSystem ["system Count with *Gravity -> Gravity;", "system Count with gravity = Gravity 1;"] "T_Count"
      assertEqual "sources" ["resource"] (map (sourceName . (.bindSrc)) system.bindings)
      assertEqual "written bindings" [0] (writtenBindings system)

   , named "a permanent resource has no binding" $ do
      system <- lowerSystem
         [ "@Resource @Permanent type Out = Out;"
         , "system Print #(Pos) with *Out, Gravity -> (Pos, Out);"
         , "system Print pos with out gravity = (Pos 1, out);"
         ] "T_Print"
      assertEqual "sources" ["entity", "resource"] (map (sourceName . (.bindSrc)) system.bindings)
      assertEqual "written bindings" [0] (writtenBindings system)

   , named "the commands have no binding" $ do
      system <- lowerEcsSystem
         [ "system Make with *Commands, Gravity -> Commands;"
         , "system Make with commands gravity = commands;"
         ] "T_Make"
      assertEqual "sources" ["resource"] (map (sourceName . (.bindSrc)) system.bindings)
      assertEqual "written bindings" [] (writtenBindings system)

   , named "a new entity gets each element of a tuple, through the stage" $ do
      system <- lowerEcsSystem spawningSystem "T_Make"
      case [ spawn | spawn@KirSpawn {} <- system.body.instructs ] of
         [spawn] -> do
            assertEqual "components" ["T_Pos", "T_Vel", "T_Enemy"] (map (.component.text) spawn.components)
            assertBool "not the stage" (isStage spawn.commands)
         found -> assertFailure ("expected one spawn, found " <> show (length found))

   , named "a tag given to a new entity has no data once erased" $ do
      analysis <- Analyzer.analyze (Analyzer.inModuleWithEcs (Analyzer.ecsTypes ++ spawningSystem)) >>= \case
         Left errors    -> assertFailure ("unexpected errors: " <> show errors)
         Right analysis -> pure analysis
      let (kiras, typeDefs, _) = lowerPrograms analysis
          erased = eraseZeroSized kiras typeDefs
          spawned = [ given | KirSpawn { components } <- concatMap (.body.instructs) (concatMap (.systems) erased.programs), given <- components ]
      assertEqual "tags" [False, False, True] (map (isUnit . (.ty)) spawned)

   , named "a system that writes nothing" $ do
      system <- lowerSystem ["system Look #(Pos) with Gravity -> ();", "system Look pos with gravity = ();"] "T_Look"
      assertEqual "written bindings" [] (writtenBindings system)
   ]

inPlaceTests :: Test
inPlaceTests = TestList
   [ named "a record update writes only the changed fields" $ do
      system <- lowerSystem (pointType : ["system Shift #(Point) -> Point;", "system Shift point = point { x = point.y };"]) "T_Shift"
      assertEqual "written fields" ["x"] (writtenFields system)

   , named "a record built whole writes each field" $ do
      system <- lowerSystem (pointType : ["system Reset #(Point) -> Point;", "system Reset point = Point { x = 1, y = 2 };"]) "T_Reset"
      assertEqual "written fields" ["x", "y"] (writtenFields system)

   , named "a field given its own value is not written" $ do
      system <- lowerSystem (pointType : ["system Keep #(Point) -> Point;", "system Keep point = point { x = point.x, y = 3 };"]) "T_Keep"
      assertEqual "written fields" ["y"] (writtenFields system)

   , named "the result tuple is not copied" $ do
      system <- lowerSystem
         ( pointType :
            [ "system Step #(Point) with *Console -> (Point, Console);"
            , "system Step point with console = (point { x = 1 }, console);"
            ]
         ) "T_Step"
      assertEqual "written fields" ["x"] (writtenFields system)
      assertEqual "instructions" (InstructionCounts { constructs = 0, fields = 0, matches = 0 }) (countInstructions system.body.instructs)

   , named "a whole store when the binding is written in a branch" $ do
      system <- lowerSystem
         ( pointType :
            [ "system Pick #(Point) -> Point;"
            , "system Pick point = match point.x with 0 -> point { x = 1 }, _ -> point;"
            ]
         ) "T_Pick"
      assertEqual "written bindings" [0] (writtenBindings system)
      assertEqual "written fields" [] (writtenFields system)
   ]

callTests :: Test
callTests = TestList
   [ named "the () of a call without parameters is no argument" $ do
      functions <- lowerFunctions ["fn g () -> Int;", "fn g = 1;", "fn f () -> Int;", "fn f = g ();"]
      let calls = functions
            |> filter (\function -> function.name.text == "T_f")
            |> concatMap (\function -> allInstructs function.body.instructs)
            |> filter isCall
      assertEqual "arguments" [0] (concatMap callArguments calls)
   ]

isCall :: KirInstruct -> Bool
isCall = \case
   KirCall {} -> True
   _          -> False

-- | The number of arguments of each call.
callArguments :: KirInstruct -> [Int]
callArguments = \case
   KirCall { args } -> [length args]
   _                -> []

errorTests :: Test
errorTests = TestList
   [ named "error ends the program with its message" $ do
      functions <- lowerFunctions (errorDeclarations ++ checkFunction)
      case panicsOf "T_check" functions of
         [panic] -> do
            assertEqual "message" "too big" panic.message
            assertBool "no result type" (not (isUnit panic.ty))
         found -> assertFailure ("expected one panic, found " <> show (length found))

   , named "the panic stays when its result has no data" $ do
      erased <- lowerAndErase
         (errorDeclarations ++ ["type Done = Done;", "fn stop (Int) -> Done;", "fn stop n = if n == 3 then error \"stop\" else Done;"])
      let functions = concatMap (.functions) erased.programs
      case panicsOf "T_stop" functions of
         [panic] -> assertBool "a result type" (isUnit panic.ty)
         found   -> assertFailure ("expected one panic, found " <> show (length found))
   ]

-- | @String@ and @error@ as @Std@ declares them.
errorDeclarations :: [Text]
errorDeclarations =
   [ "extern type String;"
   , "@Intrinsic extern fn error (String) -> a;"
   ]

checkFunction :: [Text]
checkFunction =
   [ "fn check (Int) -> Int;"
   , "fn check n = if n == 3 then error \"too big\" else n;"
   ]

-- | The panics of a function, inside its branches too.
panicsOf :: Text -> [KirFunction] -> [KirInstruct]
panicsOf name functions =
   functions
      |> filter (\function -> function.name.text == name)
      |> concatMap (\function -> allInstructs function.body.instructs)
      |> filter isPanic

isPanic :: KirInstruct -> Bool
isPanic = \case
   KirPanic {} -> True
   _           -> False

-- | A component with two fields.
pointType :: Text
pointType = "type Point = Point { x : Int, y : Int };"

-- | The fields of bindings the top level of a system writes, in order.
writtenFields :: KirSystem -> [Text]
writtenFields system =
   [ fieldName.inner
   | KirStore { dest = DestField { target = KirBindingRef _, fieldName } } <- system.body.instructs
   ]

-- | Two written components, a written resource and a read one.
fallSystem :: [Text]
fallSystem =
   [ "system Fall #(Pos, Vel) with *Console, Gravity -> ((Vel, Pos), Console);"
   , "system Fall pos vel with console gravity = ((vel, pos), console);"
   ]

lowerSystem :: [Text] -> Text -> IO KirSystem
lowerSystem declarations name = do
   analysis <- analyzed (Analyzer.ecsTypes ++ declarations)
   let (kiras, _, _) = lowerPrograms analysis
   case filter (\system -> system.name.text == name) (concatMap (.systems) kiras) of
      [system] -> pure system
      found    -> assertFailure
         ("expected one system " <> T.unpack name <> ", found " <> show (map (.name.text) found))

-- | A system of module @T@ that uses @Std.Ecs@.
lowerEcsSystem :: [Text] -> Text -> IO KirSystem
lowerEcsSystem declarations name = do
   analysis <- Analyzer.analyze (Analyzer.inModuleWithEcs (Analyzer.ecsTypes ++ declarations)) >>= \case
      Left errors    -> assertFailure ("unexpected errors: " <> show errors)
      Right analysis -> pure analysis
   let (kiras, _, _) = lowerPrograms analysis
   case filter (\system -> system.name.text == name) (concatMap (.systems) kiras) of
      [system] -> pure system
      found    -> assertFailure
         ("expected one system " <> T.unpack name <> ", found " <> show (map (.name.text) found))

-- | A system that creates an entity with two components and a tag.
spawningSystem :: [Text]
spawningSystem =
   [ "system Make with *Commands -> Commands;"
   , "system Make with commands = let (after, _) = spawn (Pos 1, Vel 2, Enemy) commands in after;"
   ]

isStage :: KirValue -> Bool
isStage = \case
   KirStage -> True
   _        -> False

isUnit :: Type -> Bool
isUnit = \case
   TyTuple [] -> True
   _          -> False

-- | The bindings the top level of a system writes, in order, each once
--   for the fields written one after another.
writtenBindings :: KirSystem -> [Int]
writtenBindings system =
   let written =
         [ bindingId.inner
         | instruction <- system.body.instructs
         , Just bindingId <- [writtenBinding instruction]
         ]
   in map head (group written)

writtenBinding :: KirInstruct -> Maybe KirBindingId
writtenBinding = \case
   KirStore { dest = DestBinding bindingId }                          -> Just bindingId
   KirStore { dest = DestField { target = KirBindingRef bindingId } } -> Just bindingId
   KirMatch { dest = DestBinding bindingId }                          -> Just bindingId
   _                                                                  -> Nothing

sourceName :: KirBindingSrc -> String
sourceName = \case
   SrcEntity   -> "entity"
   SrcResource -> "resource"

named :: String -> Assertion -> Test
named label assertion = TestLabel label (TestCase assertion)
