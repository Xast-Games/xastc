{-# LANGUAGE LambdaCase #-}
module Xast.SemAnalyzer.Systems where

import qualified Data.Set as S

import Control.Monad (filterM, forM, forM_, when)
import Control.Monad.State (modify)

import Data.List (inits)
import Data.Maybe (catMaybes)

import Xast.AST
import Xast.Error.Types
import Xast.SemAnalyzer.Exhaustive (ctorArity, lookupDeclaringModule, typeHead, typeSignatureOf)
import Xast.SemAnalyzer.Monad
import Xast.SemAnalyzer.Types

-- #### System signatures ####

-- | Checks the queries, resources and result slots of every system once every type usage is qualified.
checkedSystems :: [Program Parsed] -> SemAnalyzer [Program Parsed]
checkedSystems programs = do
   forM_ programs checkSystems
   return programs

checkSystems :: Program Parsed -> SemAnalyzer ()
checkSystems program = do
   modify $ \symTable -> symTable { currentModule = program.moduleDef.name }
   forM_ program.stmts $ \case
      StmtSystem (SysDef systemDef) -> checkSystemDef systemDef
      _                             -> pure ()

checkSystemDef :: SystemDef -> SemAnalyzer ()
checkSystemDef systemDef = do
   forM_ systemDef.entities $ \group ->
      forM_ group.types checkComponent
   forM_ systemDef.singletons checkResource
   checkResultSlots systemDef

-- | A component is not a singleton, and a type without data is queried only as a tag.
checkComponent :: Located Type -> SemAnalyzer ()
checkComponent component = do
   described <- describeType component.node
   case described of
      Just (TypeDescription EcsSingleton _) -> errSem (SESingletonInQuery component.location component.node)
      Just (TypeDescription EcsComponent False) -> errSem (SEUnmarkedZeroSized component.location component.node)
      _ -> pure ()

checkResource :: Located MarkedType -> SemAnalyzer ()
checkResource resource = do
   described <- describeType resource.node.ty
   case described of
      Just description | description.role /= EcsSingleton ->
         errSem (SEResourceNotSingleton resource.location resource.node.ty)
      _ -> pure ()

-- #### Result slots ####

-- | What a slot of a system's result holds.
data ResultSlot
   = GroupSlot
      { number :: Int            -- ^ the query group, counted from 1
      , group  :: QueriedEntity
      }
   | ResourceSlot
      { position :: Int   -- ^ among the resources after @with@, counted from 0
      , resource :: Type  -- ^ a @*@ resource
      }
   deriving (Eq, Show)

-- | One slot per query group, in order, then one per @*@ resource.
systemSlots :: SystemDef -> [ResultSlot]
systemSlots systemDef =
   let groupSlots = zipWith GroupSlot [1 ..] systemDef.entities
       resourceSlots =
         [ ResourceSlot position resource.node.ty
         | (position, resource) <- zip [0 ..] systemDef.singletons
         , resource.node.mark == Take
         ]
   in groupSlots ++ resourceSlots

-- | The written type of each slot: a tuple of one slot is the slot itself.
splitResult
   :: Int   -- ^ the number of slots
   -> Type  -- ^ the result type of the system
   -> [Type]
splitResult slotCount written = case written of
   _ | slotCount == 1 -> [written]
   TyTuple elements   -> elements
   _                  -> [written]

-- | The elements of a result: a tuple's elements, none for @()@, or the result itself.
resultElements :: Type -> [Type]
resultElements = \case
   TyTuple elements -> elements
   single           -> [single]

-- | A system's result split into its slots and the resources it creates.
data SplitResult = SplitResult
   { slotTypes :: [Type]  -- ^ the written type of each slot of 'systemSlots', if there are as many
   , created   :: [Type]  -- ^ the singletons it returns without taking them after @with@
   }
   deriving Show

-- | Splits a result. The resources a system creates come last: a singleton is
--   never a component of a group, and one taken after @with@ has its own slot,
--   so the trailing singletons that are not taken are the created ones.
splitSlots
   :: [Type]  -- ^ the singletons among the elements of the result
   -> SystemDef
   -> SplitResult
splitSlots singletons systemDef =
   let slotCount = length (systemSlots systemDef)
       taken = map (.node.ty) systemDef.singletons
       written = systemDef.retType.node
       elements = resultElements written
       isCreated element = element `elem` singletons && element `notElem` taken
       trailing = length (takeWhile isCreated (reverse elements))
       createdCount = if slotCount == 0 then trailing else min trailing (length elements - 1)
       (regular, created) = splitAt (length elements - createdCount) elements
       slotTypes
         | null created   = splitResult slotCount written
         | slotCount == 1 = [joinElements regular]
         | otherwise      = regular
   in SplitResult { slotTypes = slotTypes, created = created }

-- | The elements as one type: the element itself, or a tuple of them.
joinElements :: [Type] -> Type
joinElements = \case
   [single] -> single
   elements -> TyTuple elements

-- | The singletons among the elements of a system's result.
resultSingletons :: SystemDef -> SemAnalyzer [Type]
resultSingletons systemDef =
   filterM isSingletonType (resultElements systemDef.retType.node)

isSingletonType :: Type -> SemAnalyzer Bool
isSingletonType type' = do
   described <- describeType type'
   return (maybe False (\description -> description.role == EcsSingleton) described)

checkResultSlots :: SystemDef -> SemAnalyzer ()
checkResultSlots systemDef = do
   singletons <- resultSingletons systemDef
   let slots = systemSlots systemDef
       location = systemDef.retType.location
       writtenTypes = (splitSlots singletons systemDef).slotTypes
   if length writtenTypes /= length slots
      then errSem (SEResultSlotCount location systemDef.name (length slots) (length writtenTypes))
      else forM_ (zip slots writtenTypes) (checkSlot location systemDef.name)

checkSlot :: Location -> SystemName -> (ResultSlot, Type) -> SemAnalyzer ()
checkSlot location name (slot, slotType) = case slot of
   GroupSlot number group -> do
      problems <- groupSlotProblems group slotType
      forM_ problems $ \problem ->
         errSem (SEInvalidGroupSlot location name number problem)
   ResourceSlot _ resource ->
      when (slotType /= resource) $
         errSem (SEInvalidResourceSlot location name resource slotType)

-- | The components a group slot writes: none for @()@, the elements of a tuple, or the slot itself.
slotComponents :: Type -> [Type]
slotComponents = \case
   TyTuple elements -> elements
   single           -> [single]

-- | A group slot is @()@, one component of the group, or a tuple of its components.
groupSlotProblems :: QueriedEntity -> Type -> SemAnalyzer [GroupSlotProblem]
groupSlotProblems group slotType = do
   let queried = map (.node) group.types
       written = slotComponents slotType
   problems <- forM (zip written (inits written)) $ \(writtenType, earlier) ->
      writtenTypeProblem queried earlier writtenType
   return (catMaybes problems)

writtenTypeProblem
   :: [Type]  -- ^ the components of the group
   -> [Type]  -- ^ the components written before in the same slot
   -> Type
   -> SemAnalyzer (Maybe GroupSlotProblem)
writtenTypeProblem queried earlier writtenType
   | writtenType `notElem` queried = pure (Just (NotInGroup writtenType))
   | writtenType `elem` earlier    = pure (Just (WrittenTwice writtenType))
   | otherwise = do
      described <- describeType writtenType
      return $ case described of
         Just description | not description.hasData -> Just (WrittenMarker writtenType)
         _                                          -> Nothing

-- #### Types in the ECS ####

data TypeDescription = TypeDescription
   { role    :: EcsRole
   , hasData :: Bool
   }

-- | A type that is not declared in Xast: an extern type, a tuple, a generic.
otherType :: TypeDescription
otherType = TypeDescription { role = EcsComponent, hasData = True }

-- | The role and size of a type, or @Nothing@ for a name that is not in scope, which is reported already.
describeType :: Type -> SemAnalyzer (Maybe TypeDescription)
describeType type' = case typeHead type' of
   Just (QualifiedIdent Nothing _) -> pure Nothing
   Just qualified -> lookupDeclaringModule qualified >>= \case
      Just symbol | Just signature <- typeSignatureOf symbol -> do
         noData <- hasNoData qualified signature
         return (Just (TypeDescription signature.ecsRole (not noData)))
      _ -> pure (Just otherType)
   Nothing -> pure (Just otherType)

-- | One constructor without fields and no type parameters, as @type Marker = Marker;@.
hasNoData :: QualifiedIdent -> TypeSig -> SemAnalyzer Bool
hasNoData typeName signature = case S.toList signature.ctors of
   [ctorName] | null signature.generics -> (== 0) <$> ctorArity typeName ctorName
   _                                    -> pure False
