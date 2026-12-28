{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE LambdaCase #-}
module Xast.Lowerer.Definition where

import qualified Data.Map as M
import qualified Data.Set as S
import qualified Xast.Utils.List as L

import Control.Monad (forM, when)

import Data.List (elemIndex)
import Data.Maybe (fromMaybe)

import Xast.AST
import Xast.Lowerer.Match (lowerMatchTo)
import Xast.Lowerer.Monad (Lowerer, freshKirLocalId, freshKirName)
import Xast.Lowerer.Mono (monoType, tupleCtor)
import Xast.Lowerer.Types
import Xast.SemAnalyzer.Systems (ResultSlot (..), slotComponents, splitResult, systemSlots)
import Xast.Utils.Generic (todo__, todoAt__, unreachableWith)

lowerSystem
   :: Module
   -> SystemDef                     -- ^ the signature: its query, resources and result slots
   -> SystemImpl LivenessAnalyzed
   -> Lowerer KirSystem
lowerSystem module' systemDef impl = do
   when (length systemDef.entities > 1) $
      todoAt__ impl.location.pos "systems over several query groups"

   let writes = systemWrites systemDef
       writtenIds = S.fromList (map (.binding) writes)
   bindings <- forM (zip (map KirBindingId [0 ..]) (systemTerms systemDef)) (lowerBinding writtenIds)

   -- the parameters of the implementation are the terms, in the same order
   let entityPatterns = L.forFlat impl.entities $ \(EntityPattern entityBindings) ->
         map (.pat) entityBindings
       resourcePatterns = fromMaybe [] impl.with
       env = M.fromList
         [ (localId, KirBindingRef bindingId)
         | (bindingId, pattern') <- zip (map KirBindingId [0 ..]) (entityPatterns ++ resourcePatterns)
         , Just (ResLocal localId) <- [(patAnnotation pattern').res]
         ]

   match <- case impl.body of
      ExpMatch _ bodyMatch -> pure bodyMatch
      _ -> unreachableWith "a system body is not a `match`"
   bodyInstrs <- lowerSystemBody env (exprAnnotation impl.body).ty writes match

   let name = KirName (namespacedName module' impl.name)
   let body = KirBlock { instructs = bodyInstrs, term = KirReturn Nothing }

   return KirSystem {..}

-- | A binding the result of a system writes, and where its value is in the result.
data SystemWrite = SystemWrite
   { binding :: KirBindingId
   , path    :: [Int]  -- ^ tuple elements from the result to the value; empty for the whole result
   }
   deriving Show

-- | The terms of a system's query, in order: the components of each group, then the resources.
systemTerms :: SystemDef -> [(KirBindingSrc, Type)]
systemTerms systemDef =
   let components = L.forFlat systemDef.entities $ \group ->
         map (\component -> (SrcEntity, component.node)) group.types
       resources = L.forEach systemDef.singletons $ \resource ->
         (SrcSingleton, resource.node.ty)
   in components ++ resources

lowerBinding :: S.Set KirBindingId -> (KirBindingId, (KirBindingSrc, Type)) -> Lowerer KirBinding
lowerBinding writtenIds (bindingId, (source, termType)) = do
   bindingType <- monoType termType
   component <- case bindingType of
      TyCon qualified -> pure (KirName qualified.name.inner)
      _               -> todo__ "query terms that are not named types"
   let access = if bindingId `S.member` writtenIds then AccessWrite else AccessRead
   return KirBinding { bindType = bindingType, bindSrc = source, bindAccess = access, component = component }

-- | Every write of a system: the components its group slots name, then its @*@ resources.
systemWrites :: SystemDef -> [SystemWrite]
systemWrites systemDef =
   let slots = systemSlots systemDef
       slotTypes = splitResult (length slots) systemDef.retType.node
       slotPath index = if length slots == 1 then [] else [index]
       groupOffsets = scanl (+) 0 [ length group.types | group <- systemDef.entities ]
       componentCount = last groupOffsets
   in L.forFlat (zip3 [0 ..] slots slotTypes) $ \(index, slot, slotType) -> case slot of
         GroupSlot number group ->
            groupWrites (slotPath index) (groupOffsets !! (number - 1)) group slotType
         ResourceSlot position _ ->
            [SystemWrite (KirBindingId (componentCount + position)) (slotPath index)]

-- | The components a group slot writes, each with the binding of its term.
groupWrites
   :: [Int]          -- ^ the path to the slot
   -> Int            -- ^ the binding of the first component of the group
   -> QueriedEntity
   -> Type           -- ^ the type of the slot
   -> [SystemWrite]
groupWrites slotPath firstBinding group slotType =
   let components = slotComponents slotType
       queried = map (.node) group.types
       elementPath element = if length components == 1 then slotPath else slotPath ++ [element]
   in L.forMaybe (zip [0 ..] components) $ \(element, component) -> do
         position <- elemIndex component queried
         Just (SystemWrite (KirBindingId (firstBinding + position)) (elementPath element))

-- | A result that is one write goes straight to its binding; any other is
--   computed first, then each written value is read out of it and stored.
lowerSystemBody
   :: M.Map LocalId KirValue
   -> Type             -- ^ the result type of the body
   -> [SystemWrite]
   -> Match LivenessAnalyzed
   -> Lowerer [KirInstruct]
lowerSystemBody env resultType writes match = case writes of
   [SystemWrite binding []] -> do
      targetType <- monoType resultType
      lowerMatchTo env targetType (DestBinding binding) match
   _ -> do
      monoResultType <- monoType resultType
      resultId <- freshKirLocalId
      matchInstrs <- lowerMatchTo env monoResultType (DestLocal resultId) match
      storeInstrs <- forM writes (storeWrite resultType (KirLocalRef resultId))
      return (matchInstrs ++ concat storeInstrs)

storeWrite :: Type -> KirValue -> SystemWrite -> Lowerer [KirInstruct]
storeWrite resultType result write = do
   (readInstrs, value, valueType) <- readPath resultType result write.path
   storedType <- monoType valueType
   let store = KirStore { ty = storedType, dest = DestBinding write.binding, value = value }
   return (readInstrs ++ [store])

-- | Reads the element at a path of tuple elements, e.g. @[1, 0]@ for @(a, (b, c))@ gives @b@.
readPath :: Type -> KirValue -> [Int] -> Lowerer ([KirInstruct], KirValue, Type)
readPath valueType value = \case
   [] -> pure ([], value, valueType)
   index : rest -> case valueType of
      TyTuple elementTypes -> do
         let elementType = elementTypes !! index
         monoElementType <- monoType elementType
         dst <- freshKirName
         let readElement = KirField
               { ty        = monoElementType
               , src       = value
               , ctor      = tupleCtor elementTypes
               , fieldName = tupleFieldName index
               , dst       = dst
               }
         (restInstrs, restValue, restType) <- readPath elementType (KirVar dst) rest
         return (readElement : restInstrs, restValue, restType)
      _ -> unreachableWith "a path into a system result that is not a tuple"

lowerFunction :: KirName -> FuncImpl LivenessAnalyzed -> Lowerer KirFunction
lowerFunction name impl = do
   match <- case impl.body of
      ExpMatch _ matchExpr -> pure matchExpr
      _ -> unreachableWith "a function body is not a `match`"

   paramExprs <- case match.baseExpr of
      ExpTuple _ elements -> pure elements
      _ -> unreachableWith "a function body does not match on its argument tuple"

   paramInfos <- forM paramExprs $ \case
      ExpVar info _ ident ->
         case info.res of
            Just (ResLocal localId) -> pure (localId, ident, info.ty)
            _ -> unreachableWith ("unresolved function parameter " ++ show ident)
      _ -> unreachableWith "a function parameter is not a plain variable"

   let env = M.fromList [(localId, KirVar (KirName ident.inner)) | (localId, ident, _) <- paramInfos]
   retTy <- monoType (exprAnnotation impl.body).ty

   resultId <- freshKirLocalId
   bodyInstrs <- lowerMatchTo env retTy (DestLocal resultId) match

   params <- forM paramInfos $ \(_, ident, paramType) -> do
      monoParamType <- monoType paramType
      return KirParam { ty = monoParamType, name = KirName ident.inner }
   let body = KirBlock { instructs = bodyInstrs, term = KirReturn (Just (KirLocalRef resultId)) }

   return KirFunction {..}
