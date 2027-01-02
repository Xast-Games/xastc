{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiWayIf #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Avoid lambda using `infix`" #-}
module Xast.Codegen.C.Pass where

import qualified Data.Map as M
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Xast.Utils.List as L

import Control.Monad (forM)
import Control.Monad.Identity (Identity(runIdentity))
import Control.Monad.Reader (MonadReader(ask), asks)

import Data.Graph (stronglyConnComp, flattenSCCs)
import Data.List (find)
import Data.Maybe (fromMaybe, isJust, mapMaybe, maybeToList, listToMaybe)
import Data.Text (Text)

import Text.Megaparsec (sourceColumn, sourceLine, sourceName, unPos)

import Xast.AST
import Xast.App (App (..), AppPipeline (..))
import Xast.Codegen.C.Intrinsics (IntrinsicBody, IntrinsicSite (..), intrinsicBodies)
import Xast.Codegen.C.Monad (CCodegen, runCodegen, CCodegenEnv (..))
import Xast.Codegen.C.Types
import Xast.Config (PipelineRun (..))
import Xast.Lowerer.InPlace (allInstructs, usedValues)
import Xast.Lowerer.Types
import Xast.Utils.Generic (todo__, unreachableWith, (|>))

codegen
   :: [Kira]
   -> [KirTypeDef]
   -> [EcsTag]
   -> [KirName]  -- ^ the singletons
   -> [KirIntrinsicDef]
   -> Maybe App  -- ^ a standalone program, which gets @main@
   -> [CProgram]
codegen kira typeDefs ecsTags singletons intrinsicDefs app =
   let env = CCodegenEnv typeDefs ecsTags singletons intrinsicDefs
       definedIn = functionModules kira
       generated = do
         types        <- codegenTypeDefs
         programs     <- forM kira (codegenOne definedIn)
         registration <- codegenRegistration kira app
         let mainPrograms = maybeToList (fmap (codegenMain (createsQuit kira)) app)
         return (types : programs ++ [registration] ++ mainPrograms)
   in runIdentity (runCodegen generated env)

typeDefsFilename :: FilePath
typeDefsFilename = "xast_types.h"

codegenTypeDefs :: CCodegen CProgram
codegenTypeDefs = do
   env <- ask

   let typeDeclarations =
         L.forFlat (inDependencyOrder env.types) $ \td -> if
            | isPlainStruct td -> codegenStruct td
            | isEnum td        -> codegenEnum td
            | otherwise        -> codegenADT td

   -- After the types, since comparisons return Bool.
   -- static inline, as every module includes this header.
   let intrinsicFunctions = env.intrinsics |> map (CFunc . codegenIntrinsic)

   return CProgram
      { path = typeDefsFilename
      , includes = []
      , declarations = runtime : typeDeclarations ++ intrinsicFunctions
      }

-- | What generated code calls, defined in the header every file includes.
--   @XAST_UNREACHABLE@ stops a debug build, and lets a release one, built
--   with @NDEBUG@, drop the check.
runtime :: CDecl
runtime = CRaw $ T.unlines
   [ "#include <stdlib.h>"
   , ""
   , "_Noreturn __attribute__((cold)) static inline void xast_panic(const char* message, const char* file, int32_t line, int32_t column)"
   , "{"
   , "    fflush(stdout);"
   , "    fprintf(stderr, \"%s:%d:%d: %s\\n\", file, line, column, message);"
   , "    abort();"
   , "}"
   , ""
   , "#ifdef NDEBUG"
   , "#define XAST_UNREACHABLE(file, line, column) __builtin_unreachable()"
   , "#else"
   , "#define XAST_UNREACHABLE(file, line, column) xast_panic(\"unreachable code\", file, line, column)"
   , "#endif"
   ]

-- #### Registration in the ECS ####

registrationFilename :: FilePath
registrationFilename = "xast_register.h"

-- | Defines the ids of the ECS types, marks the singletons and registers every
--   system, in the order of @[app]@ or of its module. The host or the generated
--   @main@ calls it.
codegenRegistration :: [Kira] -> Maybe App -> CCodegen CProgram
codegenRegistration kira app = do
   env <- ask
   let systems = concatMap (.systems) kira
       scheduled = scheduledSystems systems app
       tags = env.ecsTags
       termComponents =
         [ binding.component
         | system <- systems
         , binding <- system.bindings
         , not (isUnitType binding.bindType)
         ]
       singletonComponents = filter (`notElem` tags) env.singletons
       spawned = [ component | (component, False) <- concatMap spawnedComponents kira ]
       components = L.dedup (termComponents ++ singletonComponents ++ spawned)
       declarations =
         map (CEcsDeclare . EcsDeclaration EcsComponentId) components
            ++ map (CEcsDeclare . EcsDeclaration EcsTagId) tags
            ++ map (CEcsDeclare . EcsDeclaration EcsSystemId . (.system.name)) scheduled
       body =
         map (defineEcsId "ECS_COMPONENT_DEFINE") components
            ++ map (defineEcsId "ECS_TAG_DEFINE") tags
            ++ map (markSingleton tags) env.singletons
            ++ map (registerSystem (functionBodies kira)) scheduled
       register = CFunction
         { linkage = CExternal
         , ty      = CVoid
         , name    = "xast_register"
         , args    = [CFuncArg { ty = CPointer (CStruct "ecs_world_t"), name = "world" }]
         , body    = body
         }
       includes = [ moduleHeader program.moduleName | program <- kira, not (null program.systems) ]
   return CProgram
      { path         = registrationFilename
      , includes     = includes
      , declarations = declarations ++ [CFunc register]
      }

-- | E.g. @ECS_COMPONENT_DEFINE(world, Main_Pos);@.
defineEcsId :: Text -> KirName -> CStmt
defineEcsId macro name = CExprStmt (callNamed macro [worldVar, CVar name.text])

-- | E.g. @ecs_add_id(world, ecs_id(Main_Gravity), EcsSingleton);@.
markSingleton :: [EcsTag] -> KirName -> CStmt
markSingleton tags name =
   let ecsIdOf = if name `elem` tags then CVar name.text else ecsComponentId name
   in CExprStmt (callNamed "ecs_add_id" [worldVar, ecsIdOf, CVar "EcsSingleton"])

-- | A system and whether the world runs it every frame. Otherwise @main@
--   runs it itself, once at the start or at the exit, or nothing does.
data ScheduledSystem = ScheduledSystem
   { system     :: KirSystem
   , everyFrame :: Bool
   }

-- | The systems in the order they are registered. Without @[app]@ every system
--   runs every frame, in the order of its module; with it, the systems it lists
--   come first, in its order.
scheduledSystems :: [KirSystem] -> Maybe App -> [ScheduledSystem]
scheduledSystems systems = \case
   Nothing  -> L.forEach systems (\system -> ScheduledSystem { system = system, everyFrame = True })
   Just app ->
      let listed =
            [ (name, pipeline.run == RunEveryFrame)
            | pipeline <- app.pipelines
            , name <- pipeline.systems
            ]
          inApp = L.forMaybe listed (scheduledNamed systems)
          unlisted = systems
            |> filter (\system -> system.name `notElem` map fst listed)
            |> map (\system -> ScheduledSystem { system = system, everyFrame = False })
      in inApp ++ unlisted

scheduledNamed :: [KirSystem] -> (KirName, Bool) -> Maybe ScheduledSystem
scheduledNamed systems (name, everyFrame) =
   let found = find (\system -> system.name == name) systems
   in fmap (\system -> ScheduledSystem { system = system, everyFrame = everyFrame }) found

-- | Registers a system, in the phase of every frame if it runs every frame,
--   with one term per binding and its 'stagedTerms', and keeps its id in
--   @ecs_id(Main_Move)@.
registerSystem :: M.Map KirName [KirInstruct] -> ScheduledSystem -> CStmt
registerSystem bodies scheduled =
   let system = scheduled.system
       systemName = cFunctionName system.name
       everyFrame = callNamed "ecs_ids" [callNamed "ecs_dependson" [CVar "EcsOnUpdate"]]
       phase = [ ("add", everyFrame) | scheduled.everyFrame ]
       entityDescription = CCompound
         { compoundType = Just (CStruct "ecs_entity_desc_t")
         , initializers = ("name", CStringLit systemName) : phase
         }
       entity = callNamed "ecs_entity_init" [worldVar, CUnary AddrOf entityDescription]
       bindingTerms = L.forEach system.bindings $ \binding ->
         CCompound { compoundType = Nothing, initializers = [("id", termId binding)] }
       terms = bindingTerms ++ stagedTerms bodies system
       termInitializers = [ ("query.terms", CInitList terms) | not (null terms) ]
       systemDescription = CCompound
         { compoundType = Just (CStruct "ecs_system_desc_t")
         , initializers = [("entity", entity)] ++ termInitializers ++ [("callback", CVar systemName)]
         }
       registered = callNamed "ecs_system_init" [worldVar, CUnary AddrOf systemDescription]
   in CExprStmt (CAssign (ecsComponentId system.name) registered)

-- | Terms without a source, so Flecs applies the commands of a system before the
--   next one that uses what they change. Uses come first, or a system would wait for itself.
stagedTerms :: M.Map KirName [KirInstruct] -> KirSystem -> [CExpr]
stagedTerms bodies system =
   let own = allInstructs system.body.instructs
       called = system.body.instructs
         |> calledFunctions bodies
         |> S.toList
         |> concatMap (\name -> allInstructs (M.findWithDefault [] name bodies))
       despawns = (own ++ called)
         |> any isDespawn
       spawned = (own ++ called)
         |> concatMap spawnComponents
         |> map (\given -> (given.component, isUnitType given.ty))
       written = L.dedup (L.forMaybe own singletonChange ++ spawned)
       used = system.bindings
         |> filter (not . isEntityBinding)
         |> map (\binding -> (binding.component, isUnitType binding.bindType))
         |> L.dedup
   in map (stagedTerm "EcsIn") used
   ++ map (stagedTerm "EcsOut") written
   ++ ([despawnTerm | despawns])

-- | An instruction that deletes an entity.
isDespawn :: KirInstruct -> Bool
isDespawn = \case
   KirDespawn {} -> True
   _             -> False

-- | E.g. @{ .id = ecs_id(Main_Gravity), .src.id = EcsIsEntity, .inout = EcsOut }@.
stagedTerm :: Text -> (KirName, Bool) -> CExpr
stagedTerm access (component, withoutData) =
   let componentId = if withoutData then CVar component.text else ecsComponentId component
   in CCompound
      { compoundType = Nothing
      , initializers = [("id", componentId), ("src.id", CVar "EcsIsEntity"), ("inout", CVar access)]
      }

despawnTerm :: CExpr
despawnTerm = CCompound
   { compoundType = Nothing
   , initializers = [("id", CVar "EcsWildcard"), ("src.id", CVar "EcsIsEntity"), ("inout", CVar "EcsOut")]
   }

-- | The body of every function, to follow the calls of a system.
functionBodies :: [Kira] -> M.Map KirName [KirInstruct]
functionBodies kira = kira
   |> concatMap (.functions)
   |> map (\function -> (function.name, function.body.instructs))
   |> M.fromList

-- | The functions a body calls or names, directly or through other functions.
calledFunctions :: M.Map KirName [KirInstruct] -> [KirInstruct] -> S.Set KirName
calledFunctions bodies instructs = visitFunctions bodies S.empty (namedFunctions bodies instructs)

visitFunctions :: M.Map KirName [KirInstruct] -> S.Set KirName -> [KirName] -> S.Set KirName
visitFunctions bodies visited = \case
   [] -> visited
   name : rest
      | name `S.member` visited -> visitFunctions bodies visited rest
      | otherwise ->
         let body = M.findWithDefault [] name bodies
         in visitFunctions bodies (S.insert name visited) (namedFunctions bodies body ++ rest)

-- | The functions of a body's calls and values, e.g. @step@ of @loop step s@.
namedFunctions :: M.Map KirName [KirInstruct] -> [KirInstruct] -> [KirName]
namedFunctions bodies instructs =
   let values = L.forMaybe (concatMap usedValues (allInstructs instructs)) variableName
   in filter (`M.member` bodies) (callees instructs ++ values)

variableName :: KirValue -> Maybe KirName
variableName = \case
   KirVar name -> Just name
   _           -> Nothing

-- #### The generated main ####

mainFilename :: FilePath
mainFilename = "main.c"

-- | @int main()@ of a standalone program: creates the world, runs the
--   pipelines of @[app]@ and destroys the world.
codegenMain
   :: Bool  -- ^ whether a system creates @Quit@
   -> App
   -> CProgram
codegenMain quits app =
   let worldType = CPointer (CStruct "ecs_world_t")
       start =
         [ CDeclStmt { ty = worldType, name = "world", initializer = Just (callNamed "ecs_init" []) }
         , CExprStmt (callNamed "xast_register" [worldVar])
         , CExprStmt (callNamed "setvbuf" [CVar "stdout", CVar "NULL", CVar "_IOFBF", CIntLit outputBufferSize])
         ]
       loop = if quits then frameLoopUntilQuit app.frames else frameLoop app.frames
       finish = if quits then finishWithQuitCode else [CReturn (Just (callNamed "ecs_fini" [worldVar]))]
       body = start
         ++ runPipelines app RunOnce
         ++ [loop]
         ++ runPipelines app RunAtExit
         ++ finish
       mainFunction = CFunction
         { linkage = CExternal
         , ty      = CInt
         , name    = "main"
         , args    = []
         , body    = body
         }
   in CProgram
      { path         = mainFilename
      , includes     = [registrationFilename]
      , declarations = [CFunc mainFunction]
      }

-- | The buffer of the standard output, written out once a frame.
outputBufferSize :: Integer
outputBufferSize = 65536

-- | E.g. @ecs_run(world, ecs_id(Main_Setup), 0, NULL);@ for each system of the
--   pipelines that run so, in their order.
runPipelines :: App -> PipelineRun -> [CStmt]
runPipelines app run =
   [ CExprStmt (callNamed "ecs_run" [worldVar, ecsComponentId name, CIntLit 0, CVar "NULL"])
   | pipeline <- app.pipelines
   , pipeline.run == run
   , name <- pipeline.systems
   ]

-- | Runs the frames: a number of them, or until the world is asked to quit.
frameLoop :: Maybe Int -> CStmt
frameLoop frames =
   let progress = callNamed "ecs_progress" [worldVar, CIntLit 0]
       flush = CExprStmt (callNamed "fflush" [CVar "stdout"])
   in case frames of
      Just count -> CFor { counter = "frame", count = CIntLit (toInteger count), loopBody = [CExprStmt progress, flush] }
      Nothing    -> CWhile { condition = progress, body = CBlock [flush] }

-- | The singleton that ends the program, @Std.ControlFlow.Quit@.
quitName :: KirName
quitName = KirName (namespacedName (Module [Ident "Std", Ident "ControlFlow"]) (Ident "Quit"))

-- | Whether a system creates @Quit@; only then does @main@ look for it.
createsQuit :: [Kira] -> Bool
createsQuit kira =
   let instructs = L.forFlat kira $ \program ->
         L.forFlat program.systems (\system -> allInstructs system.body.instructs)
   in any isQuitCreated instructs

isQuitCreated :: KirInstruct -> Bool
isQuitCreated = \case
   KirSetResource { component } -> component == quitName
   _                            -> False

-- | @ecs_has_id(world, ecs_id(Std_ControlFlow_Quit), ecs_id(Std_ControlFlow_Quit))@
quitExists :: CExpr
quitExists = callNamed "ecs_has_id" [worldVar, ecsComponentId quitName, ecsComponentId quitName]

-- | Runs the frames until @Quit@ exists, which is checked before each frame,
--   so @Quit@ created by a @once@ system runs no frame at all.
frameLoopUntilQuit :: Maybe Int -> CStmt
frameLoopUntilQuit frames =
   let progress = callNamed "ecs_progress" [worldVar, CIntLit 0]
       flush = CExprStmt (callNamed "fflush" [CVar "stdout"])
       stopOnQuit = CIf { condition = quitExists, thenBranch = [CBreak], elseBranch = Nothing }
       notQuit = CUnary { unaryOperator = Not, operand = quitExists }
   in case frames of
      Just count -> CFor { counter = "frame", count = CIntLit (toInteger count), loopBody = [stopOnQuit, CExprStmt progress, flush] }
      Nothing    -> CWhile { condition = CBinary { binaryOperator = And, left = notQuit, right = progress }, body = CBlock [flush] }

-- | Destroys the world and returns the code of @Quit@, or 0 without it.
finishWithQuitCode :: [CStmt]
finishWithQuitCode =
   let quit = CUnary Deref (callNamed "ecs_singleton_get" [worldVar, CVar quitName.text])
       code = CConditional { condition = quitExists, whenTrue = CMember quit "code", whenFalse = CIntLit 0 }
   in [ CDeclStmt { ty = CInt, name = "code", initializer = Just code }
      , CExprStmt (callNamed "ecs_fini" [worldVar])
      , CReturn (Just (CVar "code"))
      ]

-- | A type without data is its own id; a component has an id of its own.
termId :: KirBinding -> CExpr
termId binding
   | isUnitType binding.bindType = CVar binding.component.text
   | otherwise                   = ecsComponentId binding.component

-- | E.g. @ecs_id(Main_Pos)@.
ecsComponentId :: KirName -> CExpr
ecsComponentId name = callNamed "ecs_id" [CVar name.text]

callNamed :: Text -> [CExpr] -> CExpr
callNamed name arguments = CInvoke (CVar name) (map CExprArg arguments)

-- | E.g. @xast_panic("no pattern matches the value", "src/Main.xst", 12, 5);@.
panicAt :: Text -> Location -> CStmt
panicAt message location =
   CExprStmt (callNamed "xast_panic" (CStringLit message : sourceArguments location))

-- | The file, line and column a panic points at, e.g. @"src/Main.xst", 12, 5@.
sourceArguments :: Location -> [CExpr]
sourceArguments location =
   [ CStringLit (T.pack (sourceName location.pos))
   , CIntLit (fromIntegral (unPos (sourceLine location.pos)))
   , CIntLit (fromIntegral (unPos (sourceColumn location.pos)))
   ]

worldVar :: CExpr
worldVar = CVar "world"

-- | Type definitions with every type after the types of its fields, as C needs.
--   E.g. for
--
--   > type C = ...;
--   > type E = ...;
--   > type A = B C | D E | F;
--
--   @C@ and @E@ come before @A@, whatever order they were requested in.
inDependencyOrder :: [KirTypeDef] -> [KirTypeDef]
inDependencyOrder typeDefs = typeDefs
   |> map (\typeDef -> (typeDef, typeDef.name, fieldTypeNames typeDef))
   |> stronglyConnComp
   |> flattenSCCs

-- | E.g. @[C, E]@ for @type A = B C | D E | F;@
fieldTypeNames :: KirTypeDef -> [KirName]
fieldTypeNames typeDef =
   [ KirName qualified.name.inner
   | ctor <- typeDef.ctors
   , field <- ctor.fields
   , TyCon qualified <- [field.ty]
   ]

codegenStruct :: KirTypeDef -> [CDecl]
codegenStruct td =
   let name = td.name.text
       fields = fieldsToC (head td.ctors).fields

   in [CStructDef CStructDefinition {..}]

codegenEnum :: KirTypeDef -> [CDecl]
codegenEnum td =
   let name = td.name.text
       storage = tagStorage (length td.ctors)
       variants = td.ctors
         |> map (\ctor -> ctor.name.inner)

   in [CEnumDef CEnumDefinition {..}]

-- | The smallest unsigned integer that holds the given number of tags.
tagStorage :: Int -> CType
tagStorage count
   | count <= 256   = CUByte
   | count <= 65536 = CUShort
   | otherwise      = CUInt

codegenADT :: KirTypeDef -> [CDecl]
codegenADT td =
   let tagName = tagEnumName td.name
       tagEnum = CEnumDef CEnumDefinition
         { name     = tagName
         , storage  = tagStorage (length td.ctors)
         , variants = td.ctors |> map (\ctor -> ctor.name.inner)
         }
       payloadCtors = td.ctors |> filter carriesData
       payloadStructs = payloadCtors |> map codegenPayload
       unionMembers = L.forEach payloadCtors $ \ctor ->
         (unionMemberName td.name ctor.name, CStruct (payloadStructName ctor.name))
       taggedUnion = CTaggedUnionDef CTaggedUnionDefinition
         { name       = td.name.text
         , tagType    = CStruct tagName
         , unionTypes = unionMembers
         }

   in tagEnum : payloadStructs ++ [taggedUnion]

codegenPayload :: KirCtor -> CDecl
codegenPayload ctor = CStructDef CStructDefinition
   { name   = payloadStructName ctor.name
   , fields = fieldsToC ctor.fields
   }

fieldsToC :: [KirFieldDef] -> [(Text, CType)]
fieldsToC fields = fields
   |> map (\field -> (field.name.inner, typeToCType field.ty))

-- | A constructor without fields is only a tag: it has no payload struct and no union member.
carriesData :: KirCtor -> Bool
carriesData ctor = not (null ctor.fields)

tagEnumName :: KirName -> Text
tagEnumName typeName = typeName.text <> "_Tag"

payloadStructName :: CtorName -> Text
payloadStructName ctorName = ctorName.inner <> "_Payload"

-- | The constructor's own name, without the type prefix 'mangleCtor' gave it:
--   the union is already scoped to the type, so @Main_Shape_Circle@ is just @Circle@.
unionMemberName
   :: KirName   -- ^ the tagged union's type, e.g. @Main_Shape@
   -> CtorName  -- ^ the mangled constructor, e.g. @Main_Shape_Circle@
   -> Text
unionMemberName typeName ctorName =
   let typePrefix = typeName.text <> "_"
   in fromMaybe ctorName.inner (T.stripPrefix typePrefix ctorName.inner)

codegenOne :: M.Map KirName Module -> Kira -> CCodegen CProgram
codegenOne definedIn kira = do
   systemFns <- forM kira.systems codegenSystem
   pureFns <- forM kira.functions codegenFn

   -- Prototypes first, so functions may call each other in any order
   let functions = systemFns ++ pureFns
   let declarations = createdSingletonIds kira ++ spawnedComponentIds kira ++ map CFuncPrototype functions ++ map CFunc functions
   let path = moduleHeader kira.moduleName
   let includes = calledModuleHeaders definedIn kira

   return CProgram {..}

-- | The ids of the singletons the systems of a module create or remove. The
--   registration defines them; the module only refers to them.
createdSingletonIds :: Kira -> [CDecl]
createdSingletonIds kira =
   let created = L.dedup $ L.forFlat kira.systems $ \system ->
         L.forMaybe (allInstructs system.body.instructs) singletonChange
       declaration (component, withoutData) =
         let kind = if withoutData then EcsTagId else EcsComponentId
         in CEcsExtern EcsDeclaration { kind = kind, name = component }
   in map declaration created

-- | The ids of the components the systems and functions of a module give to
--   new entities. The registration defines them; the module only refers to them.
spawnedComponentIds :: Kira -> [CDecl]
spawnedComponentIds kira =
   let declaration (component, withoutData) =
         let kind = if withoutData then EcsTagId else EcsComponentId
         in CEcsExtern EcsDeclaration { kind = kind, name = component }
   in map declaration (spawnedComponents kira)

-- | Each component given to a new entity in a module, and whether it has no data.
spawnedComponents :: Kira -> [(KirName, Bool)]
spawnedComponents kira =
   let bodies = map (.body.instructs) kira.systems ++ map (.body.instructs) kira.functions
   in bodies
      |> concatMap allInstructs
      |> concatMap spawnComponents
      |> map (\given -> (given.component, isUnitType given.ty))
      |> L.dedup

spawnComponents :: KirInstruct -> [KirComponent]
spawnComponents = \case
   KirSpawn { components } -> components
   _                       -> []

-- | The singleton an instruction creates or removes, and whether it has no data.
singletonChange :: KirInstruct -> Maybe (KirName, Bool)
singletonChange = \case
   KirSetResource { ty, component }    -> Just (component, isUnitType ty)
   KirRemoveResource { ty, component } -> Just (component, isUnitType ty)
   _                                   -> Nothing

-- | The module of every function and system.
functionModules :: [Kira] -> M.Map KirName Module
functionModules kira = M.fromList
   [ (name, program.moduleName)
   | program <- kira
   , name <- map (.name) program.functions ++ map (.name) program.systems
   ]

-- | Headers of the other modules whose functions a module calls,
--   e.g. @["src/Geometry.h"]@ for @Main@ calling @corners@ of @Geometry@.
calledModuleHeaders :: M.Map KirName Module -> Kira -> [FilePath]
calledModuleHeaders definedIn kira =
   let bodies = map (.body) kira.functions ++ map (.body) kira.systems
   in bodies
      |> concatMap (\body -> callees body.instructs)
      |> mapMaybe (`M.lookup` definedIn)
      |> filter (/= kira.moduleName)
      |> L.dedup
      |> map moduleHeader

-- | E.g. @src/Geometry.h@ for @Geometry@.
moduleHeader :: Module -> FilePath
moduleHeader module' = moduleToPath module' ".h"

-- | Functions called by instructions, including inside matches.
callees :: [KirInstruct] -> [KirName]
callees = concatMap $ \case
   KirCall { callee = callee } -> [callee]
   KirMatch { arms = arms, fallback = fallback } ->
      let branches = map (.branch) arms ++ maybeToList fallback
      in concatMap (\branch -> callees branch.instructs) branches
   _ -> []

codegenFn :: KirFunction -> CCodegen CFunction
codegenFn func = do
   let linkage = if func.inlined then CStaticInline else CStatic
   let ty = typeToCType func.retTy
   let name = cFunctionName func.name
   let args = [CFuncArg { ty = typeToCType param.ty, name = paramName } | param <- func.params, let KirName paramName = param.name]

   body <- codegenBlock func.body

   return CFunction {..}

-- | A function name as a C identifier: @'@ is not allowed in C, so
--   @Main_map'@ becomes @Main_map_prime@. Xast names have no @_@, so this
--   cannot clash with another function.
cFunctionName :: KirName -> Text
cFunctionName functionName = T.replace "'" "_prime" functionName.text

codegenSystem :: KirSystem -> CCodegen CFunction
codegenSystem system = do
   let linkage = CStatic
   let ty = CVoid
   let KirName name = system.name
   let args = [CFuncArg
         { ty = CPointer (CStruct "ecs_iter_t")
         , name = "it"
         }]

   let indexedBindings = zip [0 ..] system.bindings
   let fieldDecls = L.forFlat indexedBindings (uncurry declareField)
   let entityDecls = L.forFlat indexedBindings (uncurry declareEntityBinding)
   bodyStmts <- codegenInstructs (systemInstructions system.body)

   -- Flecs calls a system once per table, with every entity of the table in it
   let entityLoop = CFor
         { counter  = entityIndex
         , count    = CMember (CUnary Deref (CVar "it")) "count"
         , loopBody = entityDecls ++ bodyStmts
         }
   -- a query of singletons only is called once, with a count of 0
   let queriesEntities = any (isEntityBinding . snd) indexedBindings
   let body = if queriesEntities
         then fieldDecls ++ [entityLoop]
         else fieldDecls ++ bodyStmts

   return CFunction {..}

-- | A system writes its results to its bindings and returns nothing.
systemInstructions :: KirBlock -> [KirInstruct]
systemInstructions block = case block.term of
   KirReturn Nothing -> block.instructs
   KirReturn (Just _) -> unreachableWith "a system returns a value"

isEntityBinding :: KirBinding -> Bool
isEntityBinding binding = case binding.bindSrc of
   SrcEntity   -> True
   SrcResource -> False

-- | The counter of the loop over the entities of a table.
entityIndex :: Text
entityIndex = "i"

-- | Declares the pointer to a binding's data in the table: an array with one
--   element per entity, or the one value of a singleton. A tag has no data
--   (`ecs_field` would return NULL), so it declares nothing; the index is the
--   binding's own, so the other bindings keep theirs.
declareField :: Int -> KirBinding -> [CStmt]
declareField index binding
   | isUnitType binding.bindType = []
   | otherwise =
      let bindingType = typeToCType binding.bindType
          name = case binding.bindSrc of
            SrcEntity   -> fieldArrayName index
            SrcResource -> bindingName (KirBindingId index)
          access = CInvoke (CVar "ecs_field")
            [ CExprArg (CVar "it")
            , CTypeArg bindingType
            , CExprArg (CIntLit (toInteger index))
            ]
      in [CDeclStmt (CPointer bindingType) name (Just access)]

-- | Inside the loop: the pointer to the data of the current entity, e.g. @_b0 = _f0 + i@.
declareEntityBinding :: Int -> KirBinding -> [CStmt]
declareEntityBinding index binding = case binding.bindSrc of
   SrcEntity | not (isUnitType binding.bindType) ->
      let bindingType = typeToCType binding.bindType
          current = CBinary Add (CVar (fieldArrayName index)) (CVar entityIndex)
      in [CDeclStmt (CPointer bindingType) (bindingName (KirBindingId index)) (Just current)]
   _ -> []

-- | The array of a binding's data in the table, e.g. @_f0@.
fieldArrayName :: Int -> Text
fieldArrayName index = "_f" <> T.pack (show index)

-- | The type of something erased: it has no C representation to declare or assign.
isUnitType :: Type -> Bool
isUnitType (TyTuple []) = True
isUnitType _            = False

bindingName :: KirBindingId -> Text
bindingName (KirBindingId index) = "_b" <> T.pack (show index)

codegenBlock :: KirBlock -> CCodegen [CStmt]
codegenBlock block = do
   stmts <- codegenInstructs block.instructs
   return (stmts ++ codegenTerm block.term)

codegenTerm :: KirTerm -> [CStmt]
codegenTerm (KirReturn maybeValue) = [CReturn (valueToExpr <$> maybeValue)]

codegenInstructs :: [KirInstruct] -> CCodegen [CStmt]
codegenInstructs = fmap concat . mapM codegenInstruct

codegenInstruct :: KirInstruct -> CCodegen [CStmt]
codegenInstruct = \case
   KirCall
      { ty = retType
      , callee = callee
      , args = callArgs
      , out = out
      } -> do
         let callArguments = callArgs |> map (CExprArg . valueToExpr)
         let invocation = CInvoke (CVar (cFunctionName callee)) callArguments
         case out of
            Just (KirName resultName) ->
               pure [CDeclStmt (typeToCType retType) resultName (Just invocation)]
            Nothing ->
               pure [CExprStmt invocation]

   KirAssign bindingId value ->
      pure [CExprStmt (CAssign (CVar (bindingName bindingId)) (valueToExpr value))]

   KirStore storedType dest value -> case dest of
      DestLocal localId -> pure [CDeclStmt (typeToCType storedType) (localName localId) (Just (valueToExpr value))]
      DestBinding {}    -> assignToDest dest value
      DestField {}      -> assignToDest dest value

   KirSetResource setType component value ->
      pure [CExprStmt (setSingleton setType component value)]

   KirRemoveResource removedType component ->
      pure [CExprStmt (removeSingleton removedType component)]

   KirSpawn { commands, components, dst = KirName entityName } ->
      pure (spawnEntity (valueToExpr commands) components entityName)

   KirDespawn { commands, entity } ->
      pure [CExprStmt (callNamed "ecs_delete" [valueToExpr commands, valueToExpr entity])]

   KirPanic { ty, message, location, dst = KirName resultName }
      | isUnitType ty -> pure [panicAt message location]
      -- the result is never given a value: nothing runs after the panic
      | otherwise -> pure [panicAt message location, CDeclStmt (typeToCType ty) resultName Nothing]

   KirConstruct { ty = builtType, ctor = ctor, args = fields, dst = KirName resultName } -> do
      env <- ask
      let value = constructExpr env.types builtType ctor (map valueToExpr fields)
      return [CDeclStmt (typeToCType builtType) resultName (Just value)]

   KirField { ty = fieldType, src = source, ctor = ctor, fieldName = fieldName, dst = KirName resultName } -> do
      env <- ask
      let access = fieldAccess env.types (valueToExpr source) ctor fieldName
      return [CDeclStmt (typeToCType fieldType) resultName (Just access)]

   KirMatch { ty = matchType, scrutinee = scrutinee, arms = arms, fallback = fallback, dest = dest, exhaustive = exhaustive, origin = origin } -> do
      env <- ask
      let scrutineeExpr = matchedTag env.types arms (valueToExpr scrutinee)
      codegenMatch matchType scrutineeExpr arms fallback dest exhaustive origin

-- | E.g. @ecs_entity_t t5 = ecs_new((*it).world);@, then @ecs_set_id@ for each
--   component, or @ecs_add_id@ for a tag. @ecs_set_id@ takes the address of
--   the component, so a constant is copied to a local first.
spawnEntity
   :: CExpr  -- ^ the stage, e.g. @(*it).world@
   -> [KirComponent]
   -> Text   -- ^ the new entity
   -> [CStmt]
spawnEntity world components entityName =
   let create = CDeclStmt (CStruct "ecs_entity_t") entityName (Just (callNamed "ecs_new" [world]))
       added = zip [0 ..] components
         |> concatMap (addComponent world entityName)
   in create : added

-- | @ecs_add_id@ for a tag, @ecs_set_id@ for a component with data.
addComponent
   :: CExpr  -- ^ the stage
   -> Text   -- ^ the new entity
   -> (Int, KirComponent)
   -> [CStmt]
addComponent world entityName (index, given)
   | isUnitType given.ty =
      [CExprStmt (callNamed "ecs_add_id" [world, CVar entityName, CVar given.component.text])]
   | otherwise = case given.value of
      KirConst _ ->
         let local = entityName <> "_c" <> T.pack (show index)
             copy = CDeclStmt (typeToCType given.ty) local (Just (valueToExpr given.value))
         in [copy, CExprStmt (setComponent world entityName given (CVar local))]
      _ -> [CExprStmt (setComponent world entityName given (valueToExpr given.value))]

-- | @ecs_set_id(world, entity, ecs_id(T), sizeof(T), &place)@
setComponent :: CExpr -> Text -> KirComponent -> CExpr -> CExpr
setComponent world entityName given place =
   let size = CInvoke (CVar "sizeof") [CTypeArg (typeToCType given.ty)]
       arguments = [world, CVar entityName, ecsComponentId given.component, size, CUnary AddrOf place]
   in callNamed "ecs_set_id" arguments

-- | E.g. @ecs_singleton_set_ptr((*it).world, Main_Counter, &t3)@, or
--   @ecs_add_id((*it).world, Main_Quit, Main_Quit)@ for a singleton without data.
setSingleton :: Type -> KirName -> KirValue -> CExpr
setSingleton setType component value =
   let world = CMember (CUnary Deref (CVar "it")) "world"
       typeName = CVar component.text
   in if isUnitType setType
      then callNamed "ecs_add_id" [world, typeName, typeName]
      else callNamed "ecs_singleton_set_ptr" [world, typeName, CUnary AddrOf (valueToExpr value)]

-- | E.g. @ecs_remove_id((*it).world, ecs_id(Main_Gravity), ecs_id(Main_Gravity))@;
--   a singleton without data is its own id.
removeSingleton :: Type -> KirName -> CExpr
removeSingleton removedType component =
   let world = CMember (CUnary Deref (CVar "it")) "world"
       singletonId = if isUnitType removedType then CVar component.text else ecsComponentId component
   in callNamed "ecs_remove_id" [world, singletonId, singletonId]

-- | A static inline C function for one intrinsic instance.
--   The body comes from 'intrinsicBodies'.
codegenIntrinsic :: KirIntrinsicDef -> CFunction
codegenIntrinsic instance' =
   let paramNames = map intrinsicParamName [0 .. length instance'.params - 1]
       args = zipWith intrinsicParam instance'.params paramNames
       site = IntrinsicSite
         { params      = map CVar paramNames
         , operandType = intrinsicOperandType instance'
         , resultType  = instance'.retTy
         }
       body = lookupIntrinsicBody instance'.intrinsic
   in CFunction
      { linkage = CStaticInline
      , ty      = typeToCType instance'.retTy
      , name    = instance'.name.text
      , args    = args
      , body    = body site
      }

intrinsicParam :: Type -> Text -> CFuncArg
intrinsicParam paramType paramName = CFuncArg { ty = typeToCType paramType, name = paramName }

-- | The type that picks an intrinsic's C code: its first parameter's, e.g. @Int@
--   for @opEq@ on @Int@, or its result's when it has no parameters.
intrinsicOperandType :: KirIntrinsicDef -> Type
intrinsicOperandType instance' = case instance'.params of
   first : _ -> first
   []        -> instance'.retTy

lookupIntrinsicBody :: FunctionName -> IntrinsicBody
lookupIntrinsicBody name = case M.lookup name intrinsicBodies of
   Just known -> known
   Nothing    -> unreachableWith ("the semantic analyzer let through unknown intrinsic " ++ show name)

intrinsicParamName :: Int -> Text
intrinsicParamName index = "_a" <> T.pack (show index)

-- | A value built by a constructor, in the C layout of its type:
--
--   > Circle                   // enum
--   > (Point){ ._0 = x, ._1 = y }  // plain struct
--   > (Option_Int){ .tag = Option_Int_Some, .as.Some = { ._0 = x } }  // tagged union
constructExpr
   :: [KirTypeDef]
   -> Type      -- ^ the type built
   -> CtorName
   -> [CExpr]   -- ^ the fields
   -> CExpr
constructExpr types builtType ctor fields = case typeDefOfCtor types ctor of
   Just (typeDef, kirCtor)
      | isEnum typeDef -> CVar ctor.inner
      | isPlainStruct typeDef -> CCompound
         { compoundType = Just (typeToCType builtType)
         , initializers = fieldInitializers kirCtor fields
         }
      | otherwise ->
         let tag = ("tag", CVar ctor.inner)
         in CCompound
            { compoundType = Just (typeToCType builtType)
            , initializers = tag : payloadInitializer typeDef kirCtor fields
            }
   Nothing -> unreachableWith ("constructor of no known type: " ++ show ctor)

-- | The payload of a tagged union constructor, if it has fields,
--   e.g. @.as.Some = { ._0 = x }@.
payloadInitializer :: KirTypeDef -> KirCtor -> [CExpr] -> [(Text, CExpr)]
payloadInitializer typeDef kirCtor fields
   | null kirCtor.fields = []
   | otherwise =
      let member = "as." <> unionMemberName typeDef.name kirCtor.name
          payload = CCompound
            { compoundType = Nothing
            , initializers = fieldInitializers kirCtor fields
            }
      in [(member, payload)]

-- | E.g. @[("_0", x), ("_1", y)]@ for @Point x y@.
fieldInitializers :: KirCtor -> [CExpr] -> [(Text, CExpr)]
fieldInitializers kirCtor fields =
   let fieldNames = kirCtor.fields |> map (\field -> field.name.inner)
   in zip fieldNames fields

-- | Reads a field of a constructor: @value._0@, or @value.as.Some._0@ in a tagged union.
fieldAccess :: [KirTypeDef] -> CExpr -> CtorName -> FieldName -> CExpr
fieldAccess types source ctor fieldName = case typeDefOfCtor types ctor of
   Just (typeDef, kirCtor)
      | isPlainStruct typeDef -> CMember source fieldName.inner
      | otherwise ->
         let union = CMember source "as"
             payload = CMember union (unionMemberName typeDef.name kirCtor.name)
         in CMember payload fieldName.inner
   Nothing -> unreachableWith ("field of a constructor of no known type: " ++ show ctor)

-- | What a match tests: the tag of a tagged union, otherwise the value itself,
--   e.g. @switch (opt.tag)@ for an @Option Int@, but @switch (shape)@ for an enum.
matchedTag :: [KirTypeDef] -> [KirMatchArm] -> CExpr -> CExpr
matchedTag types arms scrutinee
   | any (testsTaggedUnion types) arms = CMember scrutinee "tag"
   | otherwise                         = scrutinee

-- | Whether an arm tests a constructor of a tagged union, e.g. @Some@ of @Option Int@.
testsTaggedUnion :: [KirTypeDef] -> KirMatchArm -> Bool
testsTaggedUnion types arm = case arm.tag of
   TagLit _     -> False
   TagCtor ctor -> case typeDefOfCtor types ctor of
      Just (typeDef, _) -> isTaggedUnion typeDef
      Nothing           -> False

-- | The type a constructor belongs to, and the constructor itself.
typeDefOfCtor :: [KirTypeDef] -> CtorName -> Maybe (KirTypeDef, KirCtor)
typeDefOfCtor types ctor = listToMaybe
   [ (typeDef, kirCtor)
   | typeDef <- types
   , kirCtor <- typeDef.ctors
   , kirCtor.name == ctor
   ]

codegenMatch
   :: Type
   -> CExpr     -- ^ what is tested
   -> [KirMatchArm]
   -> Maybe KirBranch
   -> KirDest
   -> Bool
   -> Maybe Location  -- ^ the match in the source
   -> CCodegen [CStmt]
codegenMatch matchType scrutinee arms fallback dest exhaustive origin = do
   armStmts <- if canSwitch then codegenSwitch else fromMaybe [] <$> goIf arms
   return (declStmt ++ armStmts)
   where
      scrutExpr = scrutinee

      declStmt = case dest of
         _ | isUnitType matchType -> []
         DestBinding {}           -> []
         DestField {}             -> []
         DestLocal localId        -> [CDeclStmt (typeToCType matchType) (localName localId) Nothing]

      switchableTag (TagLit (LitInt _))  = True
      switchableTag (TagLit (LitChar _)) = True
      switchableTag (TagCtor _)          = True
      switchableTag _                    = False

      canSwitch =
         not (null arms)
         && all (switchableTag . (.tag)) arms
         && (isJust fallback || exhaustive || isJust origin)

      codegenSwitch = do
         cases <- forM arms $ \(KirMatchArm { tag = tag, branch = branch }) -> do
            caseStmts <- codegenBranch branch
            return (tagToExpr tag, caseStmts)
         defaultBranch <- case (fallback, unmatched) of
            (Just branch, _)       -> CDefaultStmts <$> codegenBranch branch
            (Nothing, Just stop)   -> pure (CDefaultStmts [stop])
            (Nothing, Nothing)     -> pure CDefaultUnreachable
         return [CSwitch scrutExpr cases defaultBranch]

      -- what a value no arm takes does: checked when every value has an arm, a panic otherwise
      unmatched = case origin of
         Just location | exhaustive -> Just (CExprStmt (callNamed "XAST_UNREACHABLE" (sourceArguments location)))
         Just location              -> Just (panicAt "no pattern matches the value" location)
         Nothing                    -> Nothing

      goIf :: [KirMatchArm] -> CCodegen (Maybe [CStmt])
      goIf [] = case (fallback, unmatched) of
         (Just branch, _)                      -> Just <$> codegenBranch branch
         (Nothing, Just stop) | not exhaustive -> pure (Just [stop])
         _                                     -> pure Nothing
      goIf (KirMatchArm { tag = tag, branch = branch } : rest) = do
         armStmts <- codegenBranch branch
         elseStmt <- goIf rest
         return $ Just
            [ CIf
               (CBinary Eq scrutExpr (tagToExpr tag))
               armStmts
               elseStmt
            ]

      -- the instructions of a branch, then its value written to the destination
      codegenBranch branch = do
         defStmts    <- codegenInstructs branch.instructs
         resultStmts <- assignDest branch.value
         return (defStmts ++ resultStmts)

      -- a match with an erased result has nothing to assign
      assignDest branchValue
         | isUnitType matchType = pure []
         | otherwise            = assignToDest dest branchValue

-- | Writes a value to its destination, e.g. @*_b0 = v@ or @p.x = v@.
assignToDest :: KirDest -> KirValue -> CCodegen [CStmt]
assignToDest dest value = do
   types <- asks (.types)
   let place = destPlace types dest
   return [CExprStmt (CAssign place (valueToExpr value))]

-- | The left side of an assignment to a destination.
destPlace :: [KirTypeDef] -> KirDest -> CExpr
destPlace types = \case
   DestBinding bindingId           -> valueToExpr (KirBindingRef bindingId)
   DestLocal localId               -> valueToExpr (KirLocalRef localId)
   DestField target ctor fieldName -> fieldAccess types (valueToExpr target) ctor fieldName

localName :: KirLocalId -> Text
localName (KirLocalId index) = "_l" <> T.pack (show index)

valueToExpr :: KirValue -> CExpr
valueToExpr (KirConst constTag)       = tagToExpr constTag
valueToExpr (KirVar (KirName name))   = CVar name
valueToExpr (KirBindingRef bindingId) = CUnary Deref (CVar (bindingName bindingId))
valueToExpr (KirLocalRef localId)     = CVar (localName localId)
valueToExpr KirUnit                   = unreachableWith "KirUnit reached codegen, erasure should have removed it"
valueToExpr KirStage                  = CMember (CUnary Deref (CVar "it")) "world"
valueToExpr KirEntity                 = CIndex (CMember (CUnary Deref (CVar "it")) "entities") (CVar entityIndex)

tagToExpr :: KirTag -> CExpr
tagToExpr (TagLit lit) = literalToExpr lit
tagToExpr (TagCtor ctor) = CVar ctor.inner

literalToExpr :: Literal -> CExpr
literalToExpr (LitInt int)       = CIntLit int.value
literalToExpr (LitFloat float)   = CFloatLit (realToFrac float)
literalToExpr (LitDouble double) = CFloatLit double
literalToExpr lit                = todo__ ("no C representation for literal " ++ show lit)

typeToCType :: Type -> CType
typeToCType = \case
   TyTuple []            -> CVoid
   TyCon qualified       -> namedCType qualified.name.inner
   TyFn {}               -> todo__ "function values"
   other                 -> unreachableWith ("type " ++ typename other ++ " reached codegen")

-- | C type of a named type. Extern types keep their bare name, while user types
--   arrive monomorphized, already named with their module prefix.
namedCType :: Text -> CType
namedCType = \case
   "Size"   -> CSize
   "USize"  -> CUSize
   "Long"   -> CLong
   "ULong"  -> CULong
   "Int"    -> CInt
   "UInt"   -> CUInt
   "Short"  -> CShort
   "UShort" -> CUShort
   "Byte"   -> CByte
   "UByte"  -> CUByte
   "Float"  -> CFloat
   "Double" -> CDouble
   -- the commands of a system are the stage of Flecs it runs with
   "Commands" -> CPointer (CStruct "ecs_world_t")
   "Entity"   -> CStruct "ecs_entity_t"
   name       -> CStruct name
