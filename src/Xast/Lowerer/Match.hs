{-# LANGUAGE LambdaCase #-}
module Xast.Lowerer.Match where

import qualified Data.Map as M

import Control.Monad (forM, foldM)
import Control.Monad.State (gets)

import Data.Maybe (isJust, isNothing)

import Xast.AST
import Xast.Lowerer.DecisionTree
import Xast.Lowerer.Expr (lowerExpr)
import Xast.Lowerer.Monad (Lowerer, freshKirName, freshKirLocalId)
import Xast.Lowerer.Mono (monoType, mangleCtor, qualifiedCtor, tupleCtor)
import Xast.Lowerer.Types
import Xast.Utils.Generic (todoAt__, unreachableWith)

patTy :: Pattern LivenessAnalyzed -> Type
patTy = (.ty) . patAnnotation

lowerMatchTo
   :: M.Map LocalId KirValue
   -> Location  -- ^ where the match is written, for a value no arm takes
   -> Type
   -> KirDest
   -> Match LivenessAnalyzed
   -> Lowerer [KirInstruct]
lowerMatchTo env location resultType dest match = do
   let patterns = [pattern' | MatchWing pattern' _ <- match.matches]
   let (rootExprs, tupled) = case match.baseExpr of
         ExpTuple _ elements | all (spreadsOver (length elements)) patterns -> (elements, True)
         singleExpr -> ([singleExpr], False)
   let columnCount = length rootExprs

   lowered <- mapM (lowerExpr env) rootExprs
   let scrutInstrs = concatMap fst lowered
   let rootVals = map snd lowered

   spans <- gets (.ctorSpans)
   fieldNamesOfCtor <- gets (.ctorFieldNames)
   let rows =
         [ Row (map (toPat spans fieldNamesOfCtor) (rowPatterns tupled columnCount pattern')) [] armIndex
         | (armIndex, MatchWing pattern' _) <- zip [0 ..] match.matches
         ]
   let occs = [Occ column [] | column <- [0 .. columnCount - 1]]
   let tree = compilePatterns occs rows

   let context = DTCtx
         { ctxEnv    = env
         , ctxTy     = resultType
         , ctxBodies = [body | MatchWing _ body <- match.matches]
         , ctxOrigin = location
         }
   let initialState = OccState
         { vals   = M.fromList (zip occs rootVals)
         , fields = M.empty
         }

   treeInstrs <- lowerTreeInto context initialState dest tree
   return (scrutInstrs ++ treeInstrs)

-- | A tuple pattern with a pattern for each of the given number of elements.
spreadsOver :: Int -> Pattern LivenessAnalyzed -> Bool
spreadsOver count = \case
   PatTuple _ subPatterns -> length subPatterns == count
   _                      -> False

rowPatterns :: Bool -> Int -> Pattern LivenessAnalyzed -> [Pattern LivenessAnalyzed]
rowPatterns tupled columnCount = \case
   PatTuple _ subPatterns
      | tupled, length subPatterns == columnCount -> subPatterns

   other
      | columnCount == 1 -> [other]
      | otherwise -> unreachableWith "one pattern for several scrutinees"

toPat
   :: M.Map ConstructorId Int       -- ^ constructor id -> number of constructors of its type
   -> M.Map QualifiedIdent [Ident]  -- ^ constructor -> its declared field names
   -> Pattern LivenessAnalyzed
   -> Pat
toPat spans fieldNamesOfCtor = \case
   PatVar info ident ->
      case info.res of
         Just (ResLocal localId) -> PVar localId
         _ -> unreachableWith ("unresolved variable pattern " ++ show ident)

   PatWildcard _ -> PWildCard

   -- literals never form a complete set, 
   -- so they get an unbounded span
   PatLit _ lit -> PCon (Con (TagLit lit) 0 maxBound [] []) []

   PatCon info ident args ->
      case info.res of
         Just (ResConstructor cid) ->
            let span' = M.findWithDefault maxBound cid spans
                declaredFieldNames = M.findWithDefault [] (qualifiedCtor info.ty ident) fieldNamesOfCtor
                constructor = Con (TagCtor (mangleCtor info.ty ident)) (length args) span' (map patTy args) declaredFieldNames
            in PCon constructor (map (toPat spans fieldNamesOfCtor) args)
         _ -> unreachableWith ("unresolved constructor pattern " ++ show ident)

   PatTuple _ [single] -> toPat spans fieldNamesOfCtor single
   PatTuple _ [] -> PWildCard

   PatTuple _ subPatterns ->
      let elementTypes = map patTy subPatterns
          constructor = Con
            { tag        = TagCtor (tupleCtor elementTypes)
            , arity      = length subPatterns
            , span       = 1
            , fieldTys   = elementTypes
            , fieldNames = tupleFieldNames (length subPatterns)
            }
      in PCon constructor (map (toPat spans fieldNamesOfCtor) subPatterns)

   PatList info _ -> todoAt__ info.location.pos "list patterns"

data DTCtx = DTCtx
   { ctxEnv    :: M.Map LocalId KirValue
   , ctxTy     :: Type
   , ctxBodies :: [Expr LivenessAnalyzed]
   , ctxOrigin :: Location  -- ^ where the match is written
   }

data OccState = OccState
   { vals   :: M.Map Occ KirValue
   , fields :: M.Map Occ OccField
   }

-- | What is known about a field occurrence once its parent was matched.
data OccField = OccField
   { fieldType :: Type
   , ctor      :: Ident   -- ^ constructor the field belongs to
   , fieldName :: Ident
   }

resolveOcc :: OccState -> Occ -> Lowerer ([KirInstruct], OccState, KirValue)
resolveOcc state occ = case M.lookup occ state.vals of
   Just value -> pure ([], state, value)
   Nothing -> case (occ, M.lookup occ state.fields) of
      (Occ root path@(_ : _), Just occField') -> do
         (prefix, parentState, parentVal) <- resolveOcc state (Occ root (init path))
         dst <- freshKirName
         monoFieldType <- monoType occField'.fieldType
         let instr = KirField
               { ty        = monoFieldType
               , src       = parentVal
               , ctor      = occField'.ctor
               , fieldName = occField'.fieldName
               , dst       = dst
               }
         let fieldValue = KirVar dst
         return (prefix ++ [instr], parentState { vals = M.insert occ fieldValue parentState.vals }, fieldValue)
      _ -> unreachableWith ("occurrence has no known type: " ++ show occ)

lowerTreeInto :: DTCtx -> OccState -> KirDest -> DecisionTree -> Lowerer [KirInstruct]
lowerTreeInto context state dest = \case
   DTSwap _ subTree -> lowerTreeInto context state dest subTree

   -- no arm can match
   DTFail -> pure []

   -- undoubted match
   leaf@(DTLeaf {}) -> do
      branch <- lowerBranch context state leaf
      return $ case branch of
         Just found -> found.instructs ++ [KirStore context.ctxTy dest found.value]
         Nothing -> []

   -- a type with a single constructor has no tag to test: the pattern always matches
   DTSwitch occ [(constructor, subTree)] _ | isOnlyConstructor constructor -> do
      (prefix, scrutState, _) <- resolveOcc state occ
      let armState = withConstructorFields occ constructor scrutState
      subInstrs <- lowerTreeInto context armState dest subTree
      return (prefix ++ subInstrs)

   DTSwitch occ cases def -> do
      (prefix, scrutState, scrut) <- resolveOcc state occ

      armBranches <- forM cases $ \(constructor, subTree) -> do
         let armState = withConstructorFields occ constructor scrutState
         branch <- lowerBranch context armState subTree
         return (constructor, branch)

      fallback <- case def of
         Nothing -> pure Nothing
         Just defaultTree -> lowerBranch context scrutState defaultTree

      -- arms that can never succeed are dropped
      let arms = [KirMatchArm { tag = constructor.tag, branch = armBranch } | (constructor, Just armBranch) <- armBranches]
      let exhaustive = isNothing def && all (isJust . snd) armBranches

      return (prefix ++ [KirMatch
         { ty = context.ctxTy
         , scrutinee = scrut
         , arms = arms
         , fallback = fallback
         , dest = dest
         , exhaustive = exhaustive
         , origin = Just context.ctxOrigin
         }])

-- | Whether a constructor is the only one of its type, e.g. @B@ in @type A = B Int@.
isOnlyConstructor :: Con -> Bool
isOnlyConstructor constructor = case constructor.tag of
   TagCtor _ -> constructor.span == 1
   TagLit _  -> False

-- | Makes the fields of a matched constructor known as children of its occurrence.
withConstructorFields
   :: Occ       -- ^ occurrence the constructor was matched on
   -> Con       -- ^ the matched constructor
   -> OccState
   -> OccState
withConstructorFields occ constructor state =
   let childFields = M.fromList
         [ (occField occ fieldIndex, OccField { fieldType = fieldType, ctor = ctor, fieldName = fieldName })
         | TagCtor ctor <- [constructor.tag]
         , (fieldIndex, fieldType, fieldName) <- zip3 [0 ..] constructor.fieldTys constructor.fieldNames
         ]
   in OccState { vals = state.vals, fields = M.union childFields state.fields }

lowerBranch :: DTCtx -> OccState -> DecisionTree -> Lowerer (Maybe KirBranch)
lowerBranch context state = \case
   DTSwap _ subTree -> lowerBranch context state subTree
   DTFail -> pure Nothing

   DTLeaf armIndex binds -> do
      (prefix, _, env') <- foldM bindOcc ([], state, context.ctxEnv) binds
      (instrs, val) <- lowerExpr env' (context.ctxBodies !! armIndex)
      return (Just KirBranch { instructs = prefix ++ instrs, value = val })

   switch@(DTSwitch {}) -> do
      result <- freshKirLocalId
      instrs <- lowerTreeInto context state (DestLocal result) switch
      return (Just KirBranch { instructs = instrs, value = KirLocalRef result })
   where
      bindOcc (prefix, currentState, env) (localId, occ) = do
         (instrs, nextState, value) <- resolveOcc currentState occ
         return (prefix ++ instrs, nextState, M.insert localId value env)
