{-# LANGUAGE LambdaCase #-}
module Xast.Lowerer.EraseZero where

import qualified Data.Map as M
import qualified Data.Set as S
import qualified Xast.Utils.List as L

import Data.List (mapAccumL, partition)

import Xast.AST
import Xast.Lowerer.Types
import Xast.Utils.Generic ((|>), unreachableWith)

data EraseResult = EraseResult
   { programs  :: [Kira]
   , types     :: [KirTypeDef]
   , ecsTags   :: [KirName]  -- ^ zero-sized @Tag and @Resource types: they have no data
   , resources :: [KirName]  -- ^ every @Resource type, with data or without
   }

eraseZeroSized :: [Kira] -> [KirTypeDef] -> EraseResult
eraseZeroSized kira typeDefs =
   let context = newErasureContext kira typeDefs
       zstNames = context.zstTypes
       (zeroTypeDefs, realTypeDefs) = typeDefs |> partition (isZeroSizedTypeDef zstNames)
       erasedTypeDefs =
         L.forEach realTypeDefs $ \typeDef ->
            let realCtors =
                  L.forEach typeDef.ctors $ \ctor ->
                     let realFields = ctor.fields
                           |> filter (\field -> field.ty
                              |> not . isZeroSized zstNames
                           )
                     in ctor { fields = realFields }
            in KirTypeDef
               { name = typeDef.name
               , ctors = realCtors
               , mods = typeDef.mods
               }
       tags = zeroTypeDefs
         |> filter (\typeDef -> isTag typeDef || isResource typeDef)
         |> filter (not . isPermanent)
         |> map (.name)
       resources = typeDefs
         |> filter (\typeDef -> isResource typeDef && not (isPermanent typeDef))
         |> map (.name)
       erasedKira = L.forEach kira (eraseProgram context)

   in EraseResult 
      { programs  = erasedKira
      , types     = erasedTypeDefs
      , ecsTags   = tags
      , resources = resources
      }

-- | Drops the zero-sized parameters of an intrinsic instance, as calls drop
--   their arguments, and turns a zero-sized result into unit.
eraseIntrinsic :: [KirTypeDef] -> KirIntrinsicDef -> KirIntrinsicDef
eraseIntrinsic typeDefs instance' =
   let zstNames = zstSet typeDefs
       keptParams = instance'.params |> filter (not . isZeroSized zstNames)
       resultType = if isZeroSized zstNames instance'.retTy then TyTuple [] else instance'.retTy
   in KirIntrinsicDef
      { name      = instance'.name
      , intrinsic = instance'.intrinsic
      , params    = keptParams
      , retTy     = resultType
      }

-- | What the erasure of one function did to its signature.
data ErasedSignature = ErasedSignature
   { keepParams   :: [Bool]  -- ^ one flag per original parameter, False = dropped
   , erasedReturn :: Bool    -- ^ the return type was zero-sized and became unit
   }
   deriving Show

-- | Facts about the whole program, computed once and shared by every function.
data ErasureContext = ErasureContext
   { zstTypes   :: S.Set KirName                  -- ^ zero-sized types
   , zstCtors   :: S.Set CtorName                 -- ^ constructors of zero-sized types
   , signatures :: M.Map KirName ErasedSignature  -- ^ erased signature of every function
   }

-- | State while erasing one function body.
data ErasureEnv = ErasureEnv
   { context        :: ErasureContext     -- ^ shared by every function
   , erasedVars     :: S.Set KirName      -- ^ params and call/field results that were dropped
   , erasedLocals   :: S.Set KirLocalId   -- ^ locals that were stored with a zero-sized type
   , erasedBindings :: S.Set KirBindingId -- ^ system bindings of zero-sized (tag) components
   }

-- | The program-wide facts, including the erased signature of every function.
newErasureContext
   :: [Kira]        -- ^ every lowered program
   -> [KirTypeDef]  -- ^ the original type definitions, before erasure
   -> ErasureContext
newErasureContext programs typeDefs =
   let zstNames = zstSet typeDefs
   in ErasureContext
      { zstTypes   = zstNames
      , zstCtors   = zeroSizedCtors typeDefs zstNames
      , signatures = buildSignatures zstNames programs
      }

-- | Start of a function body: nothing erased yet.
newErasureEnv :: ErasureContext -> ErasureEnv
newErasureEnv sharedContext = ErasureEnv
   { context        = sharedContext
   , erasedVars     = S.empty
   , erasedLocals   = S.empty
   , erasedBindings = S.empty
   }

-- | The erased signature of every function, by function name.
--   It must be complete before any body is rewritten, because a call has to
--   know which parameters of its callee were dropped.
buildSignatures
   :: S.Set KirName  -- ^ zero-sized types
   -> [Kira]
   -> M.Map KirName ErasedSignature
buildSignatures zstNames programs =
   let entries = 
         L.forFlat programs $ \prog ->
            L.forEach prog.functions $ \function ->
               (function.name, erasedSignatureOf zstNames function)
   in M.fromList entries

erasedSignatureOf :: S.Set KirName -> KirFunction -> ErasedSignature
erasedSignatureOf zstNames function =
   ErasedSignature
      { keepParams   = function.params |> map (isRealParam zstNames)
      , erasedReturn = isZeroSized zstNames function.retTy
      }

-- | A parameter that still exists after erasure.
isRealParam :: S.Set KirName -> KirParam -> Bool
isRealParam zstNames param = (not . isZeroSized zstNames) param.ty

-- | Drops zero-sized parameters and turns a zero-sized return type into unit.
--   The returned environment starts with the dropped parameters marked erased,
--   ready for rewriting the body.
eraseFunctionHeader
   :: ErasureContext
   -> KirFunction
   -> (KirFunction, ErasureEnv)
eraseFunctionHeader context function =
   let signature = lookupSignature context function.name
       (keptParams, droppedParams) = splitParams signature.keepParams function.params
       droppedNames = droppedParams 
         |> map (.name) 
         |> S.fromList
       newReturnType = if signature.erasedReturn then TyTuple [] else function.retTy
       newFunction = KirFunction
          { name   = function.name
          , params = keptParams
          , retTy  = newReturnType
          , body   = function.body
          , inlined = function.inlined
          }
       env = (newErasureEnv context) { erasedVars = droppedNames }
   in (newFunction, env)

-- | The erased signature of a function that is known to exist in the program.
lookupSignature :: ErasureContext -> KirName -> ErasedSignature
lookupSignature context name = case M.lookup name context.signatures of
   Just signature -> signature
   Nothing        -> unreachableWith $ "no erased signature for function " <> show name

-- | Splits parameters by their keep flag, into (kept, dropped).
splitParams :: [Bool] -> [KirParam] -> ([KirParam], [KirParam])
splitParams keepFlags params =
   let flagged = zip keepFlags params
       (kept, dropped) = partition fst flagged
   in (map snd kept, map snd dropped)

-- | Erases one lowered program: every function and every system.
eraseProgram :: ErasureContext -> Kira -> Kira
eraseProgram context program = Kira
   { moduleName = program.moduleName
   , systems    = L.forEach program.systems (eraseSystem context)
   , functions  = L.forEach program.functions (eraseFunction context)
   }

-- | Erases the header of a function, then its body and its return.
eraseFunction :: ErasureContext -> KirFunction -> KirFunction
eraseFunction context function =
   let (headerFunction, env) = eraseFunctionHeader context function
       signature = lookupSignature context function.name
       (_, bodyInstructs) = eraseInstructs env function.body.instructs
       bodyTerm = eraseTerm signature function.body.term
   in KirFunction
      { name   = headerFunction.name
      , params = headerFunction.params
      , retTy  = headerFunction.retTy
      , body   = KirBlock { instructs = bodyInstructs, term = bodyTerm }
      , inlined = function.inlined
      }

-- | A function with an erased return type returns nothing.
eraseTerm :: ErasedSignature -> KirTerm -> KirTerm
eraseTerm signature term
   | signature.erasedReturn = KirReturn Nothing
   | otherwise              = term

-- | Erases a system body. Every binding stays, so the query and the field
--   indices keep their positions, but a zero-sized (tag) binding gets the unit
--   type and no longer has data to read.
eraseSystem :: ErasureContext -> KirSystem -> KirSystem
eraseSystem context system =
   let zstNames = context.zstTypes
       erasedIds = erasedBindingIds zstNames system.bindings
       env = (newErasureEnv context) { erasedBindings = erasedIds }
       (_, bodyInstructs) = eraseInstructs env system.body.instructs
   in KirSystem
      { name     = system.name
      , bindings = L.forEach system.bindings (eraseBinding zstNames)
      , body     = KirBlock { instructs = bodyInstructs, term = system.body.term }
      }

-- | Ids of the bindings whose component is zero-sized, i.e. a tag.
erasedBindingIds :: S.Set KirName -> [KirBinding] -> S.Set KirBindingId
erasedBindingIds zstNames bindings = zip [0 ..] bindings
   |> filter (\(_, binding) -> isZeroSized zstNames binding.bindType)
   |> map (KirBindingId . fst)
   |> S.fromList

eraseBinding :: S.Set KirName -> KirBinding -> KirBinding
eraseBinding zstNames binding
   | isZeroSized zstNames binding.bindType = binding { bindType = TyTuple [] }
   | otherwise = binding

-- | Erases a list of instructions in order, threading the environment:
--   what one instruction erases is known to the instructions after it.
eraseInstructs :: ErasureEnv -> [KirInstruct] -> (ErasureEnv, [KirInstruct])
eraseInstructs env instructs =
   let (finalEnv, erasedGroups) = mapAccumL eraseInstruct env instructs
   in (finalEnv, concat erasedGroups)

eraseInstruct :: ErasureEnv -> KirInstruct -> (ErasureEnv, [KirInstruct])
eraseInstruct env instruct = case instruct of
   KirCall {}           -> eraseCall env instruct
   KirConstruct {}      -> eraseConstruct env instruct
   KirAssign {}         -> eraseAssign env instruct
   KirStore {}          -> eraseStore env instruct
   KirSetResource {}    -> (env, [eraseSetResource env instruct])
   KirRemoveResource {} -> (env, [eraseRemoveResource env instruct])
   KirSpawn {}          -> (env, [eraseSpawn env instruct])
   KirDespawn {}        -> (env, [instruct])
   KirPanic {}          -> erasePanic env instruct
   KirField {}          -> eraseField env instruct
   KirMatch {}          -> eraseMatch env instruct

-- | Drops the arguments of erased parameters. A call whose result is
--   zero-sized stays as a statement without a result.
eraseCall :: ErasureEnv -> KirInstruct -> (ErasureEnv, [KirInstruct])
eraseCall env call =
   let keptArgs = keepCallArgs env call.callee call.args
       resultErased = isZeroSized env.context.zstTypes call.ty
       newResultType = if resultErased then TyTuple [] else call.ty
       newOut = if resultErased then Nothing else call.out
       newEnv = case call.out of
          Just resultName | resultErased -> markVarErased env resultName
          _                              -> env
       erased = KirCall
          { ty     = newResultType
          , callee = call.callee
          , args   = keptArgs
          , out    = newOut
          }
   in (newEnv, [erased])

-- | The arguments that still exist. A function of the program says which of its
--   parameters were dropped; an extern function is judged by the values alone.
keepCallArgs :: ErasureEnv -> KirName -> [KirValue] -> [KirValue]
keepCallArgs env callee args = case M.lookup callee env.context.signatures of
   Just signature -> zip signature.keepParams args
      |> filter fst
      |> map snd
   Nothing -> args |> filter (not . isErasedValue env)

-- | Building a zero-sized value is dropped, and so are zero-sized fields,
--   as they are dropped from the type too.
eraseConstruct :: ErasureEnv -> KirInstruct -> (ErasureEnv, [KirInstruct])
eraseConstruct env construct
   | isZeroSized env.context.zstTypes construct.ty = (markVarErased env construct.dst, [])
   | otherwise =
      let keptArgs = construct.args |> filter (not . isErasedValue env)
          erased = KirConstruct
            { ty   = construct.ty
            , ctor = construct.ctor
            , args = keptArgs
            , dst  = construct.dst
            }
      in (env, [erased])

-- | Writing an erased value, or writing to an erased binding, does nothing.
eraseAssign :: ErasureEnv -> KirInstruct -> (ErasureEnv, [KirInstruct])
eraseAssign env assign
   | assign.binding `S.member` env.erasedBindings = (env, [])
   | isErasedValue env assign.value               = (env, [])
   | otherwise                                    = (env, [assign])

-- | A resource without data is still created, only without a value.
eraseSetResource :: ErasureEnv -> KirInstruct -> KirInstruct
eraseSetResource env set
   | isZeroSized env.context.zstTypes set.ty =
      KirSetResource { ty = TyTuple [], component = set.component, value = KirUnit }
   | otherwise = set

eraseRemoveResource :: ErasureEnv -> KirInstruct -> KirInstruct
eraseRemoveResource env removal
   | isZeroSized env.context.zstTypes removal.ty =
      KirRemoveResource { ty = TyTuple [], component = removal.component }
   | otherwise = removal

-- | The commands and the entity always have data; only the components may not.
eraseSpawn :: ErasureEnv -> KirInstruct -> KirInstruct
eraseSpawn env spawn =
   KirSpawn
      { commands   = spawn.commands
      , components = map (eraseComponent env) spawn.components
      , dst        = spawn.dst
      }

-- | A tag has no data: it is still added, only without a value.
eraseComponent :: ErasureEnv -> KirComponent -> KirComponent
eraseComponent env given
   | isZeroSized env.context.zstTypes given.ty =
      KirComponent { ty = TyTuple [], component = given.component, value = KirUnit }
   | otherwise = given

-- | The panic stays; a zero-sized result it stands for is erased.
erasePanic :: ErasureEnv -> KirInstruct -> (ErasureEnv, [KirInstruct])
erasePanic env panic
   | isZeroSized env.context.zstTypes panic.ty =
      let erased = KirPanic
            { ty       = TyTuple []
            , message  = panic.message
            , location = panic.location
            , dst      = panic.dst
            }
      in (markVarErased env panic.dst, [erased])
   | otherwise = (env, [panic])

-- | Storing a zero-sized value is dropped. A local that was to hold it becomes
--   erased, so later uses of that local disappear too.
eraseStore :: ErasureEnv -> KirInstruct -> (ErasureEnv, [KirInstruct])
eraseStore env store
   | isZeroSized env.context.zstTypes store.ty = (markDestErased env store.dest, [])
   | otherwise                                 = (env, [store])

-- | Reading a zero-sized field is dropped, and what it would have bound is erased.
eraseField :: ErasureEnv -> KirInstruct -> (ErasureEnv, [KirInstruct])
eraseField env field
   | isZeroSized env.context.zstTypes field.ty = (markVarErased env field.dst, [])
   | otherwise                                 = (env, [field])

-- | A match with a zero-sized result keeps its branches, which may still do
--   things, but stops producing a value. A match on a zero-sized scrutinee has
--   only one possible branch, so that branch is taken directly.
eraseMatch :: ErasureEnv -> KirInstruct -> (ErasureEnv, [KirInstruct])
eraseMatch env match =
   let resultErased = isZeroSized env.context.zstTypes match.ty
       envAfter = if resultErased then markDestErased env match.dest else env
   in if isErasedValue env match.scrutinee
         then (envAfter, inlineOnlyBranch env resultErased match.ty match.dest match.arms match.fallback)
         else
            let newArms = L.forEach match.arms $ \arm -> KirMatchArm
                  { tag    = arm.tag
                  , branch = eraseBranch env resultErased arm.branch
                  }
                newFallback = fmap (eraseBranch env resultErased) match.fallback
                newMatchType = if resultErased then TyTuple [] else match.ty
                erased = KirMatch
                  { ty         = newMatchType
                  , scrutinee  = match.scrutinee
                  , arms       = newArms
                  , fallback   = newFallback
                  , dest       = match.dest
                  , exhaustive = match.exhaustive
                  , origin     = match.origin
                  }
            in (envAfter, [erased])

-- | The match is on a value that no longer exists, so there was only one
--   constructor to match: run its branch, then store its value if it has one.
inlineOnlyBranch
   :: ErasureEnv
   -> Bool        -- ^ the match result is zero-sized
   -> Type
   -> KirDest
   -> [KirMatchArm]
   -> Maybe KirBranch
   -> [KirInstruct]
inlineOnlyBranch env resultErased matchType dest arms fallback =
   let chosenBranch = case arms of
          (arm : _) -> Just arm.branch
          []        -> fallback
   in case chosenBranch of
         Nothing -> []
         Just branch ->
            let (_, branchInstructs) = eraseInstructs env branch.instructs
                storeResult = [KirStore matchType dest branch.value | not resultErased]
            in branchInstructs ++ storeResult

-- | Erases the inside of a branch. What is defined in a branch is not visible
--   outside it, so its environment is not kept.
eraseBranch :: ErasureEnv -> Bool -> KirBranch -> KirBranch
eraseBranch env resultErased branch =
   let (_, branchInstructs) = eraseInstructs env branch.instructs
       branchValue = if resultErased then KirUnit else branch.value
   in KirBranch { instructs = branchInstructs, value = branchValue }

markVarErased :: ErasureEnv -> KirName -> ErasureEnv
markVarErased env name = env { erasedVars = S.insert name env.erasedVars }

markDestErased :: ErasureEnv -> KirDest -> ErasureEnv
markDestErased env = \case
   DestLocal localId -> env { erasedLocals = S.insert localId env.erasedLocals }
   DestBinding {}    -> env
   DestField {}      -> env

-- | Constructors of zero-sized types, e.g. @X@ of @type X = X@.
zeroSizedCtors :: [KirTypeDef] -> S.Set KirName -> S.Set CtorName
zeroSizedCtors typeDefs zstNames =
   let zeroSizedDefs = typeDefs |> filter (isZeroSizedTypeDef zstNames)
       ctorNames = L.forFlat zeroSizedDefs $ \typeDef ->
         L.forEach typeDef.ctors (.name)
   in S.fromList ctorNames

isZeroSizedTypeDef :: S.Set KirName -> KirTypeDef -> Bool
isZeroSizedTypeDef zstNames typeDef = typeDef.name `S.member` zstNames

-- | Whether a value no longer exists after erasure.
--   Values carry no types, so this goes by what the environment has seen erased.
isErasedValue :: ErasureEnv -> KirValue -> Bool
isErasedValue env = \case
   KirConst (TagCtor ctor) -> ctor `S.member` env.context.zstCtors
   KirConst (TagLit _)     -> False
   KirVar name             -> name `S.member` env.erasedVars
   KirLocalRef localId     -> localId `S.member` env.erasedLocals
   KirBindingRef bindingId -> bindingId `S.member` env.erasedBindings
   KirUnit                 -> True
   KirStage                -> False
   KirEntity               -> False

isZeroSized :: S.Set KirName -> Type -> Bool
isZeroSized zstNames = \case
   TyCon qualified -> KirName qualified.name.inner `S.member` zstNames
   TyTuple []      -> True
   TyFn {}         -> False
   other           -> unreachableWith $ "invalid type in EraseZero phase: " <> show other

zstSet :: [KirTypeDef] -> S.Set KirName
zstSet typeDefs =
   let typeDefMap = L.intoMap typeDefs (.name)
       candidates = typeDefs
         |> filter (\td ->
            let isSingleCtor = L.isSingleton td.ctors
                ctorsSuitable = td.ctors
                  |> filter (\ctor -> any (unhandyField typeDefMap . (.ty)) ctor.fields)
                  |> null
            in isSingleCtor && ctorsSuitable
         )

       waitingOn =
         L.forEach candidates $ \typeDef ->
            let count = (head typeDef.ctors).fields
                  |> filter (notUnit . (.ty))
                  |> length
            in (typeDef.name, count)

       pairs =
         L.forFlat candidates $ \container ->
            L.forMaybe (head container.ctors).fields $ \field ->
               fmap (, container.name) (fieldTypeName field.ty)

       dependents =
         M.fromListWith (++)
            [ (typeName, [containerName]) | (typeName, containerName) <- pairs ]

       queue = waitingOn
         |> filter (\(_, count) -> count == 0)
         |> map fst

   in goZst queue dependents (M.fromList waitingOn) S.empty

goZst
   :: [KirName]               -- ^ queue of ZST being processed
   -> M.Map KirName [KirName] -- ^ map of types to dependent types, waiting on
   -> M.Map KirName Int       -- ^ map of types to dependent types count 
   -> S.Set KirName           -- ^ initial set of ZST
   -> S.Set KirName           -- ^ final set of ZST
goZst [] _ _ final = final
goZst (zst:queueRest) deps waitingOn initial =
   let newSet = S.insert zst initial
       dependentTypes = M.findWithDefault [] zst deps
       newWaitingOn = L.updateKeys dependentTypes (subtract 1) waitingOn
       dependentDeduped = L.dedup dependentTypes
       newZsts = flip filter dependentDeduped $ \name ->
         let count = newWaitingOn M.! name
         in count == 0
       newQueue = newZsts ++ queueRest
   in goZst newQueue deps newWaitingOn newSet

notUnit :: Type -> Bool
notUnit (TyTuple []) = False
notUnit _ = True

fieldTypeName :: Type -> Maybe KirName
fieldTypeName = \case
   TyCon qualified -> Just (KirName qualified.name.inner)
   TyFn {}         -> Nothing
   TyTuple []      -> Nothing
   other           -> unreachableWith $ "invalid type in EraseZero phase: " <> show other

unhandyField :: M.Map KirName KirTypeDef -> Type -> Bool
unhandyField typeDefs ty = case fieldTypeName ty of
   Just name ->
      let foundType = M.lookup (KirName name.text) typeDefs
      in maybe True isMultiCtor foundType -- maybe True to support builtins

   Nothing -> False

isMultiCtor :: KirTypeDef -> Bool
isMultiCtor = not . L.isSingleton . (.ctors)