{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE OverloadedStrings #-}
module Xast.Lowerer.Definition where

import qualified Data.Map as M
import qualified Data.Set as S
import qualified Xast.Utils.List as L

import Control.Monad (filterM, forM, when)
import Control.Monad.State (gets)

import Data.List (elemIndex, mapAccumL)
import Data.Maybe (catMaybes, fromMaybe, isJust, mapMaybe)

import Xast.AST
import Xast.Lowerer.InPlace (RecordLayout (..), writeInPlace)
import Xast.Lowerer.Match (lowerMatchTo)
import Xast.Lowerer.Monad (Lowerer, freshKirLocalId, freshKirName)
import Xast.Lowerer.Mono (instanceFields, mangleCtor, monoType, splitApp, tupleCtor)
import Xast.Lowerer.Types
import Xast.SemAnalyzer.Systems (ResultSlot (..), SplitResult (..), optionalResource, resultElements, slotComponents, slotResource, splitSlots, systemSlots, isEntityType)
import Xast.Utils.Generic (todo__, todoAt__, unreachableWith, (|>))

lowerSystem
   :: Module
   -> SystemDef                     -- ^ the signature: its query, resources and result slots
   -> SystemImpl LivenessAnalyzed
   -> Lowerer KirSystem
lowerSystem module' systemDef impl = do
   when (length systemDef.entities > 1) $
      todoAt__ impl.location.pos "systems over several query groups"

   terms <- systemTerms systemDef
   (writes, created) <- resultWrites systemDef terms
   let writtenIds = writes
         |> map (.binding)
         |> S.fromList
   bindings <- terms
      |> filter hasBinding
      |> mapM (lowerBinding writtenIds)

   match <- case impl.body of
      ExpMatch _ bodyMatch -> pure bodyMatch
      _ -> unreachableWith "a system body is not a `match`"
   let env = parameterValues terms impl
       bodyInfo = exprAnnotation impl.body
   bodyInstrs <- lowerSystemBody env bodyInfo.location bodyInfo.ty writes created match
   layouts <- writtenLayouts writtenIds terms

   let name = KirName (namespacedName module' impl.name)
   let body = KirBlock { instructs = writeInPlace layouts bodyInstrs, term = KirReturn Nothing }

   return KirSystem {..}

-- | A term of a system's query, with its binding.
data SystemTerm = SystemTerm
   { source  :: KirBindingSrc
   , ty      :: Type
   , binding :: Maybe KirBindingId  -- ^ none for a @Permanent resource and for the commands
   }
   deriving Show

-- | The terms of a system's query, in order: the components of each group,
--   then the resources. A @Permanent resource has no data and the commands are
--   the stage of the world, so neither gets a binding.
systemTerms :: SystemDef -> Lowerer [SystemTerm]
systemTerms systemDef = do
   let components = L.forFlat systemDef.entities $ \group ->
         L.forEach group.types $ \component -> (SrcEntity, component.node)
       resources = L.forEach systemDef.resources $ \resource ->
         (SrcResource, resource.node.ty)
       queried = components ++ resources
   unbound <- mapM (isUnboundTerm . snd) queried
   let bindings = numberBindings unbound
   return $ L.forEach (zip queried bindings) $ \((source, termType), binding) ->
      SystemTerm { source = source, ty = termType, binding = binding }

hasBinding :: SystemTerm -> Bool
hasBinding term = isJust term.binding

-- | What the result of a system writes to its bindings, and the resources it creates.
resultWrites :: SystemDef -> [SystemTerm] -> Lowerer ([SystemWrite], [CreatedWrite])
resultWrites systemDef terms = do
   resources <- resultElements systemDef.retType.node
      |> filterM isResourceSlot
   let (termWrites, createdWrites) = systemWrites resources systemDef
       writes = termWrites
         |> mapMaybe (bindingWrite terms)
   created <- createdWrites
      |> filterM createsResource
   return (writes, created)

-- | An element of a result that is a resource, or an @Option@ of one.
isResourceSlot :: Type -> Lowerer Bool
isResourceSlot element = isResourceType (slotResource element)

-- | A @Permanent resource always exists, so creating it does nothing.
createsResource :: CreatedWrite -> Lowerer Bool
createsResource write = not <$> isPermanentType write.resource

-- | The value of each parameter of the implementation: its parameters are the
--   terms, in the same order.
parameterValues :: [SystemTerm] -> SystemImpl LivenessAnalyzed -> M.Map LocalId KirValue
parameterValues terms impl =
   let entityPatterns = L.forFlat impl.entities $ \(EntityPattern entityBindings) ->
         map (.pat) entityBindings
       resourcePatterns = fromMaybe [] impl.with
       patterns = entityPatterns ++ resourcePatterns
   in zip terms patterns
      |> mapMaybe parameterValue
      |> M.fromList

-- | The local a parameter binds, with the value of its term.
parameterValue :: (SystemTerm, Pattern LivenessAnalyzed) -> Maybe (LocalId, KirValue)
parameterValue (term, pattern') = case (patAnnotation pattern').res of
   Just (ResLocal localId) -> Just (localId, termValue term)
   _                       -> Nothing

-- | A term the result of a system writes, and where its value is in the result.
data TermWrite = TermWrite
   { term     :: Int    -- ^ the position of the term in the query
   , path     :: [Int]  -- ^ tuple elements from the result to the value; empty for the whole result
   , optional :: Bool   -- ^ the value is an @Option@: @None@ removes the resource
   }
   deriving Show

-- | A binding the result of a system writes, and where its value is in the result.
data SystemWrite = SystemWrite
   { binding  :: KirBindingId
   , path     :: [Int]
   , optional :: Bool
   }
   deriving Show

-- | A resource the result of a system creates, or replaces, and where its value is in the result.
data CreatedWrite = CreatedWrite
   { resource :: Type   -- ^ the resource
   , path     :: [Int]
   , optional :: Bool   -- ^ the value is an @Option@: @None@ creates nothing
   }
   deriving Show

-- | The binding of each term, numbered without the terms that have none.
numberBindings
   :: [Bool]  -- ^ for each term, whether it has no binding
   -> [Maybe KirBindingId]
numberBindings unbound =
   let step next isUnbound
         | isUnbound = (next, Nothing)
         | otherwise = (next + 1, Just (KirBindingId next))
   in snd (mapAccumL step 0 unbound)

-- | The write of a term with a binding; a term without one has nothing to store.
bindingWrite :: [SystemTerm] -> TermWrite -> Maybe SystemWrite
bindingWrite terms write = do
   bindingId <- (terms !! write.term).binding
   Just SystemWrite { binding = bindingId, path = write.path, optional = write.optional }

-- | The record of each written binding whose type has one constructor.
writtenLayouts :: S.Set KirBindingId -> [SystemTerm] -> Lowerer (M.Map KirBindingId RecordLayout)
writtenLayouts writtenIds terms = do
   layouts <- forM terms $ \term -> case term.binding of
      Just bindingId | bindingId `S.member` writtenIds -> do
         layout <- recordLayout term.ty
         return (fmap (bindingId,) layout)
      _ -> pure Nothing
   return (layouts |> catMaybes |> M.fromList)

recordLayout :: Type -> Lowerer (Maybe RecordLayout)
recordLayout termType = case splitApp termType of
   (TyCon typeName, _) -> do
      template <- gets (M.lookup typeName . (.typeTmpls))
      case fmap (.ctors) template of
         Just [single] -> do
            fields <- instanceFields termType
            let ctor = mangleCtor termType single.name
            return (Just RecordLayout { ctor = ctor, fields = fields })
         _ -> pure Nothing
   _ -> pure Nothing

-- | A term without a binding: a @Permanent resource, which has no data; the
--   entity of the loop; or the commands.
isUnboundTerm :: Type -> Lowerer Bool
isUnboundTerm termType
   | isCommandsType termType = pure True
   | isEntityType termType   = pure True
   | otherwise               = isPermanentType termType

-- | The value of a term in the body: its binding, the stage for the commands,
--   the entity of the loop, or nothing for a @Permanent resource.
termValue :: SystemTerm -> KirValue
termValue term
   | isCommandsType term.ty = KirStage
   | isEntityType term.ty   = KirEntity
   | otherwise              = maybe KirUnit KirBindingRef term.binding

-- | @Std.Ecs.Commands@: in a system it is the stage of the world, not a term of its query.
isCommandsType :: Type -> Bool
isCommandsType = \case
   TyCon qualified -> qualified == commandsTypeName
   _               -> False

commandsTypeName :: QualifiedIdent
commandsTypeName =
   let ecsModule = Module [Ident "Std", Ident "Ecs"]
   in QualifiedIdent { moduleName = Just ecsModule, name = Ident "Commands" }

-- | A type declared @Permanent, which always exists and has no term in a query.
isPermanentType :: Type -> Lowerer Bool
isPermanentType = hasTypeModifier ModPermanent

-- | A type declared @Resource.
isResourceType :: Type -> Lowerer Bool
isResourceType = hasTypeModifier ModResource

hasTypeModifier :: Modifier -> Type -> Lowerer Bool
hasTypeModifier modifier termType = case termType of
   TyCon qualified -> do
      template <- gets (M.lookup qualified . (.typeTmpls))
      return (maybe False (\typeDef -> modifier `elem` typeDef.modifiers) template)
   _ -> pure False

lowerBinding :: S.Set KirBindingId -> SystemTerm -> Lowerer KirBinding
lowerBinding writtenIds term = do
   bindingType <- monoType term.ty
   component <- case bindingType of
      TyCon qualified -> pure (KirName qualified.name.inner)
      _               -> todo__ "query terms that are not named types"
   let isWritten = maybe False (`S.member` writtenIds) term.binding
       access = if isWritten then AccessWrite else AccessRead
   return KirBinding { bindType = bindingType, bindSrc = term.source, bindAccess = access, component = component }

-- | Every write of a system: the components its group slots name and its @*@
--   resources, then the resources it creates.
systemWrites
   :: [Type]  -- ^ the resources among the elements of the result
   -> SystemDef
   -> ([TermWrite], [CreatedWrite])
systemWrites resources systemDef =
   let slots = systemSlots systemDef
       split = splitSlots resources systemDef
       elementCount = length (resultElements systemDef.retType.node)
       regularCount = elementCount - length split.created
       slotPath index = regularSlotPath (length slots) regularCount (null split.created) index
       groupOffsets = scanl (+) 0 [ length group.types | group <- systemDef.entities ]
       componentCount = last groupOffsets
       termWrites = L.forFlat (zip3 [0 ..] slots split.slotTypes) $ \(index, slot, slotType) -> case slot of
         GroupSlot number group ->
            groupWrites (slotPath index) (groupOffsets !! (number - 1)) group slotType
         ResourceSlot position _ ->
            [TermWrite (componentCount + position) (slotPath index) (isJust (optionalResource slotType))]
       createdWrites = L.forEach (zip [regularCount ..] split.created) $ \(index, element) ->
         CreatedWrite
            { resource = slotResource element
            , path     = if elementCount == 1 then [] else [index]
            , optional = isJust (optionalResource element)
            }
   in (termWrites, createdWrites)

-- | Where a slot is in the result. A single slot is the whole result, or,
--   before created resources, the elements before them.
regularSlotPath
   :: Int   -- ^ the number of slots
   -> Int   -- ^ the number of elements the slots take
   -> Bool  -- ^ whether the system creates nothing
   -> Int   -- ^ the slot
   -> [Int]
regularSlotPath slotCount regularCount createsNothing index
   | slotCount /= 1     = [index]
   | createsNothing     = []
   | regularCount > 1   = []
   | otherwise          = [index]

-- | The components a group slot writes, each with its term.
groupWrites
   :: [Int]          -- ^ the path to the slot
   -> Int            -- ^ the term of the first component of the group
   -> QueriedEntity
   -> Type           -- ^ the type of the slot
   -> [TermWrite]
groupWrites slotPath firstTerm group slotType =
   let components = slotComponents slotType
       queried = map (.node) group.types
       elementPath element = if length components == 1 then slotPath else slotPath ++ [element]
   in L.forMaybe (zip [0 ..] components) $ \(element, component) -> do
         position <- elemIndex component queried
         Just (TermWrite (firstTerm + position) (elementPath element) False)

-- | A result that is one write goes straight to its binding; any other is
--   computed first, then each written value is read out of it and stored.
lowerSystemBody
   :: M.Map LocalId KirValue
   -> Location         -- ^ where the body is written
   -> Type             -- ^ the result type of the body
   -> [SystemWrite]
   -> [CreatedWrite]
   -> Match LivenessAnalyzed
   -> Lowerer [KirInstruct]
lowerSystemBody env location resultType writes created match = case (writes, created) of
   ([SystemWrite binding [] False], []) -> do
      targetType <- monoType resultType
      lowerMatchTo env location targetType (DestBinding binding) match
   _ -> do
      monoResultType <- monoType resultType
      resultId <- freshKirLocalId
      matchInstrs <- lowerMatchTo env location monoResultType (DestLocal resultId) match
      storeInstrs <- forM writes (storeWrite resultType (KirLocalRef resultId))
      createInstrs <- forM created (createResource resultType (KirLocalRef resultId))
      return (matchInstrs ++ concat storeInstrs ++ concat createInstrs)

-- | Sets the resource to its value in the result; an @Option@ sets it only for @Some@.
createResource :: Type -> KirValue -> CreatedWrite -> Lowerer [KirInstruct]
createResource resultType result write = do
   (readInstrs, value, valueType) <- readPath resultType result write.path
   setType <- monoType write.resource
   component <- resourceComponent setType
   let set resource = KirSetResource { ty = setType, component = component, value = resource }
   setInstrs <- if write.optional
      then matchOption valueType write.resource value (\resource -> [set resource]) []
      else pure [set value]
   return (readInstrs ++ setInstrs)

-- | Stores the value into its binding; an @Option@ stores it for @Some@ and
--   removes the resource for @None@.
storeWrite :: Type -> KirValue -> SystemWrite -> Lowerer [KirInstruct]
storeWrite resultType result write = do
   (readInstrs, value, valueType) <- readPath resultType result write.path
   let resource = if write.optional then slotResource valueType else valueType
   storedType <- monoType resource
   let store stored = KirStore { ty = storedType, dest = DestBinding write.binding, value = stored }
   storeInstrs <- if write.optional
      then do
         component <- resourceComponent storedType
         let removal = KirRemoveResource { ty = storedType, component = component }
         matchOption valueType resource value (\stored -> [store stored]) [removal]
      else pure [store value]
   return (readInstrs ++ storeInstrs)

-- | The name of a resource in the ECS, e.g. @Main_Counter@.
resourceComponent :: Type -> Lowerer KirName
resourceComponent = \case
   TyCon qualified -> pure (KirName qualified.name.inner)
   _               -> unreachableWith "a resource that is not a named type"

-- | Does one thing with the value of @Some@ and another for @None@.
matchOption
   :: Type                           -- ^ the @Option@, as annotated
   -> Type                           -- ^ what it holds
   -> KirValue
   -> (KirValue -> [KirInstruct])    -- ^ for @Some@, given its value
   -> [KirInstruct]                  -- ^ for @None@
   -> Lowerer [KirInstruct]
matchOption optionType heldType option whenSome whenNone = do
   monoHeld <- monoType heldType
   _ <- monoType optionType
   held <- freshKirName
   resultId <- freshKirLocalId
   let someCtor = mangleCtor optionType (Ident "Some")
       noneCtor = mangleCtor optionType (Ident "None")
       readHeld = KirField { ty = monoHeld, src = option, ctor = someCtor, fieldName = tupleFieldName 0, dst = held }
       someBranch = KirBranch { instructs = readHeld : whenSome (KirVar held), value = KirUnit }
       noneBranch = KirBranch { instructs = whenNone, value = KirUnit }
       arms =
         [ KirMatchArm { tag = TagCtor someCtor, branch = someBranch }
         , KirMatchArm { tag = TagCtor noneCtor, branch = noneBranch }
         ]
   return
      [ KirMatch
         { ty         = TyTuple []
         , scrutinee  = option
         , arms       = arms
         , fallback   = Nothing
         , dest       = DestLocal resultId
         , exhaustive = True
         , origin     = Nothing
         }
      ]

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

lowerFunction
   :: KirName
   -> Bool  -- ^ whether it is written @Inline
   -> FuncImpl LivenessAnalyzed
   -> Lowerer KirFunction
lowerFunction name inlined impl = do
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
   bodyInstrs <- lowerMatchTo env (exprAnnotation impl.body).location retTy (DestLocal resultId) match

   params <- forM paramInfos $ \(_, ident, paramType) -> do
      monoParamType <- monoType paramType
      return KirParam { ty = monoParamType, name = KirName ident.inner }
   let body = KirBlock { instructs = bodyInstrs, term = KirReturn (Just (KirLocalRef resultId)) }

   return KirFunction {..}
