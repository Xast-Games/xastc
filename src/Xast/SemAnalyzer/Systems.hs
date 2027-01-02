{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
module Xast.SemAnalyzer.Systems where

import qualified Data.Map as M
import qualified Data.Set as S

import Control.Monad (filterM, forM, forM_, unless, when)
import Control.Monad.State (gets, modify)

import Data.Function (on)
import Data.List (inits, nubBy)
import Data.Maybe (catMaybes, fromMaybe)

import Xast.AST
import Xast.Error.Types
import Xast.SemAnalyzer.Exhaustive (ctorArity, lookupDeclaringModule, typeHead, typeSignatureOf)
import Xast.SemAnalyzer.Monad
import Xast.SemAnalyzer.Types
import Xast.SemAnalyzer.Unify (resolve)
import Xast.Utils.Generic ((|>))

-- #### System signatures ####

-- | Checks the queries, resources and result slots of every system once every type usage is qualified.
checkedSystems :: [Program Parsed] -> SemAnalyzer [Program Parsed]
checkedSystems programs = do
   let permanents = permanentTypes programs
   forM_ programs (checkSystems permanents)
   return programs

-- | Every type declared @Permanent.
permanentTypes :: [Program Parsed] -> S.Set QualifiedIdent
permanentTypes programs = S.fromList
   [ QualifiedIdent { moduleName = Just program.moduleDef.name, name = typeDef.name }
   | program <- programs
   , StmtTypeDef typeDef <- program.stmts
   , ModPermanent `elem` typeDef.modifiers
   ]

checkSystems :: S.Set QualifiedIdent -> Program Parsed -> SemAnalyzer ()
checkSystems permanents program = do
   modify $ \symTable -> symTable { currentModule = program.moduleDef.name }
   forM_ program.stmts $ \case
      StmtSystem (SysDef systemDef) -> checkSystemDef permanents systemDef
      _                             -> pure ()

checkSystemDef :: S.Set QualifiedIdent -> SystemDef -> SemAnalyzer ()
checkSystemDef permanents systemDef = do
   forM_ systemDef.entities $ \group ->
      forM_ group.types checkComponent

   forM_ systemDef.entities checkNotOnlyEntity

   forM_ systemDef.resources checkResource
   checkResultSlots systemDef
   checkPermanentOptions permanents systemDef

-- | A group has a component besides @Entity@, which is not a term.
checkNotOnlyEntity :: QueriedEntity -> SemAnalyzer ()
checkNotOnlyEntity group = case group.types of
   first : _ | all (isEntityType . (.node)) group.types ->
      errSem (SEOnlyEntityInGroup first.location)
   _ -> pure ()

-- | A component is not a resource, and a type without data is queried only as a tag.
checkComponent :: Located Type -> SemAnalyzer ()
checkComponent component = do
   described <- describeType component.node
   case described of
      Just (TypeDescription EcsResource _) -> errSem (SEResourceInQuery component.location component.node)
      Just (TypeDescription EcsComponent False) -> errSem (SEUnmarkedZeroSized component.location component.node)
      _ -> pure ()

checkResource :: Located MarkedType -> SemAnalyzer ()
checkResource resource = do
   described <- describeType resource.node.ty
   case described of
      Just description | description.role /= EcsResource ->
         errSem (SEUnmarkedResource resource.location resource.node.ty)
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
         | (position, resource) <- zip [0 ..] systemDef.resources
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

-- | @Std.Option.Option@.
optionTypeName :: QualifiedIdent
optionTypeName = QualifiedIdent { moduleName = Just (Module [Ident "Std", Ident "Option"]), name = Ident "Option" }

-- | The resource of an optional slot, e.g. @Gravity@ of @Option Gravity@.
optionalResource :: Type -> Maybe Type
optionalResource = \case
   TyApp (TyCon typeName) resource | typeName == optionTypeName -> Just resource
   _                                                            -> Nothing

-- | The resource a slot is about: the slot itself, or what its @Option@ holds.
slotResource :: Type -> Type
slotResource slotType = fromMaybe slotType (optionalResource slotType)

-- | The elements of a result: a tuple's elements, none for @()@, or the result itself.
resultElements :: Type -> [Type]
resultElements = \case
   TyTuple elements -> elements
   single           -> [single]

-- | A system's result split into its slots and the resources it creates.
data SplitResult = SplitResult
   { slotTypes :: [Type]  -- ^ the written type of each slot of 'systemSlots', if there are as many
   , created   :: [Type]  -- ^ the resources it returns without taking them after @with@
   }
   deriving Show

-- | Splits a result. The resources a system creates come last: a resource is
--   never a component of a group, and one taken after @with@ has its own slot,
--   so the trailing resources that are not taken are the created ones.
--   A created resource may be optional, @Option R@: @None@ creates nothing.
splitSlots
   :: [Type]  -- ^ the elements of the result that are resources, or an @Option@ of one
   -> SystemDef
   -> SplitResult
splitSlots resources systemDef =
   let slotCount = length (systemSlots systemDef)
       taken = map (.node.ty) systemDef.resources
       written = systemDef.retType.node
       elements = resultElements written
       isCreated element = element `elem` resources && slotResource element `notElem` taken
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

-- | The elements of a system's result that are resources, or an @Option@ of one.
resultResources :: SystemDef -> SemAnalyzer [Type]
resultResources systemDef =
   filterM (isResourceType . slotResource) (resultElements systemDef.retType.node)

isResourceType :: Type -> SemAnalyzer Bool
isResourceType type' = do
   described <- describeType type'
   return (maybe False (\description -> description.role == EcsResource) described)

checkResultSlots :: SystemDef -> SemAnalyzer ()
checkResultSlots systemDef = do
   resources <- resultResources systemDef
   let slots = systemSlots systemDef
       location = systemDef.retType.location
       writtenTypes = (splitSlots resources systemDef).slotTypes
   if length writtenTypes /= length slots
      then errSem (SEResultSlotCount location systemDef.name (length slots) (length writtenTypes))
      else do
         forM_ (zip slots writtenTypes) (checkSlot location systemDef.name)
         unless (null systemDef.entities) $
            forM_ (zip slots writtenTypes) (checkRemoval location systemDef.name)

checkSlot :: Location -> SystemName -> (ResultSlot, Type) -> SemAnalyzer ()
checkSlot location name (slot, slotType) = case slot of
   GroupSlot number group -> do
      problems <- groupSlotProblems group slotType
      forM_ problems $ \problem ->
         errSem (SEInvalidGroupSlot location name number problem)
   -- @Option R@ hands the resource back with @Some@ and removes it with @None@
   ResourceSlot _ resource ->
      when (slotType /= resource && optionalResource slotType /= Just resource) $
         errSem (SEInvalidResourceSlot location name resource slotType)

-- | A system with a query group never removes a resource: the removal waits
--   until the system ends, so the entities after @None@ would still use it.
checkRemoval :: Location -> SystemName -> (ResultSlot, Type) -> SemAnalyzer ()
checkRemoval location name (slot, slotType) = case slot of
   ResourceSlot _ resource | optionalResource slotType == Just resource ->
      errSem (SERemovalWithGroup location name resource)
   _ -> pure ()

-- | A @Permanent resource always exists, so no slot of it is optional.
checkPermanentOptions :: S.Set QualifiedIdent -> SystemDef -> SemAnalyzer ()
checkPermanentOptions permanents systemDef =
   forM_ (resultElements systemDef.retType.node) $ \element -> case optionalResource element of
      Just resource@(TyCon typeName) | typeName `S.member` permanents ->
         errSem (SEOptionalPermanent systemDef.retType.location systemDef.name resource)
      _ -> pure ()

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
   | isEntityType writtenType      = pure (Just WrittenEntity)
   | writtenType `notElem` queried = pure (Just (NotInGroup writtenType))
   | writtenType `elem` earlier    = pure (Just (WrittenTwice writtenType))
   | otherwise                     = do
      described <- describeType writtenType
      return $ case described of
         Just description | not description.hasData -> Just (WrittenMarker writtenType)
         _                                          -> Nothing

-- #### Types in the ECS ####

-- | @Std.Ecs.Entity@, and no other type of that name.
isEntityType :: Type -> Bool
isEntityType = \case
   TyCon qualified -> qualified == entityTypeQualified
   _               -> False

data TypeDescription = TypeDescription
   { role    :: EcsRole
   , hasData :: Bool
   }

-- | A type without a declaration of its own: a tuple, a generic.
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
      -- its data is not known, so it is taken to have some
      Just SymbolExternType { ecsRole } -> pure (Just (TypeDescription ecsRole True))
      _ -> pure (Just otherType)
   Nothing -> pure (Just otherType)

-- | One constructor without fields and no type parameters, as @type Marker = Marker;@.
hasNoData :: QualifiedIdent -> TypeSig -> SemAnalyzer Bool
hasNoData typeName signature = case S.toList signature.ctors of
   [ctorName] | null signature.generics -> (== 0) <$> ctorArity typeName ctorName
   _                                    -> pure False

-- #### Bundles ####

-- | Reports every value given as a @bundle@ that is not components. Run after
--   type checking, when the variable of each @bundle@ has its type.
reportInvalidBundles :: SemAnalyzer ()
reportInvalidBundles = do
   constraints <- gets (M.toList . (.tyVarConstraints))
   -- one report per expression, even if it introduced several variables
   let bundles = constraints
         |> filter isBundleConstraint
         |> nubBy ((==) `on` ((.origin) . snd))
   forM_ bundles $ \(varId, constraint) -> do
      bundleType <- resolve (TyVar varId)
      problems <- bundleProblems bundleType
      forM_ problems $ \problem ->
         errSem (SEInvalidBundle constraint.origin bundleType problem)

isBundleConstraint :: (Int, TyVarConstraint) -> Bool
isBundleConstraint (_, constraint) = constraint.kind == TyBundle

-- | The problems of a bundle, a component or a tuple of them. A variable is
--   reported as ambiguous, and @bundle@ itself is checked where its generic
--   function is called.
bundleProblems :: Type -> SemAnalyzer [BundleProblem]
bundleProblems = \case
   TyVar _        -> pure []
   TyInt TyBundle -> pure []
   TyInvalid      -> pure []
   bundleType     -> do
      let components = resultElements bundleType
      problems <- forM (zip components (inits components)) $ \(component, earlier) ->
         componentProblem earlier component
      return (catMaybes problems)

componentProblem
   :: [Type]  -- ^ the components before it in the same bundle
   -> Type
   -> SemAnalyzer (Maybe BundleProblem)
componentProblem earlier component
   | component `elem` earlier    = pure (Just (RepeatedInBundle component))
   | not (isNamedType component) = pure (Just (NotAComponent component))
   | otherwise                   = do
      described <- describeType component
      return $ case described of
         Just description | description.role == EcsResource -> Just (ResourceInBundle component)
         Just description | description.role == EcsComponent, not description.hasData -> Just (UnmarkedInBundle component)
         _ -> Nothing

-- | A declared type, e.g. @Pos@ or @Wrapper Int@, that is not a number type.
isNamedType :: Type -> Bool
isNamedType component = case typeHead component of
   Just qualified -> qualified `notElem` numberTypesQualified
   Nothing        -> False
