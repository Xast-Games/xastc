{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE RecordWildCards #-}
module Xast.Lowerer.InPlace where

import qualified Data.Map as M
import qualified Data.Set as S
import qualified Xast.Utils.List as L

import Data.List (mapAccumL)
import Data.Maybe (maybeToList)

import Xast.AST
import Xast.Lowerer.Types

-- | The constructor and the fields of a record a system writes.
data RecordLayout = RecordLayout
   { ctor   :: CtorName
   , fields :: [(FieldName, Type)]  -- ^ in declaration order, monomorphic
   }

-- | Writes the result of a system in place: its values reach the bindings
--   without copies of the result, and a record gets only the fields that changed.
writeInPlace
   :: M.Map KirBindingId RecordLayout  -- ^ the record of each written binding
   -> [KirInstruct]
   -> [KirInstruct]
writeInPlace layouts instructs =
   let (forwarding, forwarded) = forwardValues instructs
       narrowing = newNarrowing layouts forwarding.bindingCopies forwarded
       narrowed = L.forFlat forwarded (narrowStore narrowing)
   in dropUnused narrowed

-- | What is known about the values of a body while it is walked in order.
data Forwarding = Forwarding
   { forwardedNames  :: M.Map KirName KirValue     -- ^ names that are other values
   , forwardedLocals :: M.Map KirLocalId KirValue  -- ^ locals that are other values
   , builtTuples     :: M.Map KirName [KirValue]   -- ^ the elements of each tuple built
   , bindingCopies   :: M.Map KirName KirBindingId -- ^ names read out of a tuple that held a binding
   , storedOnce      :: S.Set KirLocalId
   }

-- | Uses each value read out of a tuple, or kept in a local stored once, instead of the copy.
forwardValues :: [KirInstruct] -> (Forwarding, [KirInstruct])
forwardValues instructs =
   let start = Forwarding
         { forwardedNames  = M.empty
         , forwardedLocals = M.empty
         , builtTuples     = M.empty
         , bindingCopies   = M.empty
         , storedOnce      = localsStoredOnce instructs
         }
   in mapAccumL forwardInstruct start instructs

forwardInstruct :: Forwarding -> KirInstruct -> (Forwarding, KirInstruct)
forwardInstruct forwarding instruct =
   let forwarded = mapValues (forwardValue forwarding) instruct
   in (learnValue forwarding forwarded, forwarded)

forwardValue :: Forwarding -> KirValue -> KirValue
forwardValue forwarding = \case
   value@(KirVar name)         -> M.findWithDefault value name forwarding.forwardedNames
   value@(KirLocalRef localId) -> M.findWithDefault value localId forwarding.forwardedLocals
   other                       -> other

-- | What an instruction tells about the value it gives.
learnValue :: Forwarding -> KirInstruct -> Forwarding
learnValue forwarding = \case
   KirConstruct { ty, ctor, args, dst }
      | isTupleOf ty ctor -> forwarding { builtTuples = M.insert dst args forwarding.builtTuples }

   KirField { src = KirVar tuple, fieldName, dst }
      | Just elements <- M.lookup tuple forwarding.builtTuples
      , Just element <- tupleElement elements fieldName
      , isForwardable element ->
         forwarding { forwardedNames = M.insert dst element forwarding.forwardedNames }

   KirField { src = KirVar tuple, fieldName, dst }
      | Just elements <- M.lookup tuple forwarding.builtTuples
      , Just (KirBindingRef binding) <- tupleElement elements fieldName ->
         forwarding { bindingCopies = M.insert dst binding forwarding.bindingCopies }

   KirStore { dest = DestLocal localId, value }
      | localId `S.member` forwarding.storedOnce
      , isForwardable value ->
         forwarding { forwardedLocals = M.insert localId value forwarding.forwardedLocals }

   _ -> forwarding

-- | A tuple's constructor is named like its type.
isTupleOf :: Type -> CtorName -> Bool
isTupleOf builtType ctor = case builtType of
   TyCon qualified -> qualified.name == ctor
   _               -> False

tupleElement :: [KirValue] -> FieldName -> Maybe KirValue
tupleElement elements fieldName =
   let named = zip (map tupleFieldName [0 ..]) elements
   in lookup fieldName named

-- | A binding is read where it is used, and may change before that.
isForwardable :: KirValue -> Bool
isForwardable = \case
   KirBindingRef _ -> False
   _               -> True

localsStoredOnce :: [KirInstruct] -> S.Set KirLocalId
localsStoredOnce instructs =
   let stored = L.forFlat (allInstructs instructs) $ \instruct ->
         [ localId | Just (DestLocal localId) <- [instructDest instruct] ]
       counts = M.fromListWith (+) [ (localId, 1 :: Int) | localId <- stored ]
   in M.keysSet (M.filter (== 1) counts)

-- | What the top level of a body tells about the stores into its bindings.
data Narrowing = Narrowing
   { layouts     :: M.Map KirBindingId RecordLayout
   , records     :: M.Map KirName (CtorName, [KirValue])  -- ^ each record built, with its fields
   , fieldReads  :: M.Map KirName (KirBindingId, FieldName)  -- ^ each field read out of a binding
   , copies      :: M.Map KirName KirBindingId
   , writeCounts :: M.Map KirBindingId Int
   }

newNarrowing
   :: M.Map KirBindingId RecordLayout
   -> M.Map KirName KirBindingId  -- ^ names that hold what a binding held
   -> [KirInstruct]
   -> Narrowing
newNarrowing layouts copies instructs =
   let records = M.fromList
         [ (dst, (ctor, args)) | KirConstruct { ctor, args, dst } <- instructs ]
       fieldReads = M.fromList
         [ (dst, (binding, fieldName))
         | KirField { src = KirBindingRef binding, fieldName, dst } <- instructs
         ]
       written = L.forFlat (allInstructs instructs) writtenBinding
       writeCounts = M.fromListWith (+) [ (binding, 1) | binding <- written ]
   in Narrowing { layouts, records, fieldReads, copies, writeCounts }

-- | A record stored whole into a binding becomes a store of each field that
--   differs from what the binding holds. What the binding already holds needs no store.
narrowStore :: Narrowing -> KirInstruct -> [KirInstruct]
narrowStore narrowing instruct = case instruct of
   KirStore { dest = DestBinding binding, value = KirBindingRef source }
      | source == binding -> []

   KirStore { dest = DestBinding binding, value = KirVar copy }
      | M.lookup copy narrowing.copies == Just binding
      , M.lookup binding narrowing.writeCounts == Just 1 -> []

   KirStore { dest = DestBinding binding, value = KirVar record }
      | Just layout <- M.lookup binding narrowing.layouts
      , Just (ctor, args) <- M.lookup record narrowing.records
      , ctor == layout.ctor
      , length args == length layout.fields
      , M.lookup binding narrowing.writeCounts == Just 1 ->
         L.forMaybe (zip layout.fields args) (changedField narrowing binding layout.ctor)

   _ -> [instruct]

-- | The store of a field, unless its value was read out of that same field.
changedField
   :: Narrowing
   -> KirBindingId
   -> CtorName
   -> ((FieldName, Type), KirValue)  -- ^ the field and its new value
   -> Maybe KirInstruct
changedField narrowing binding ctor ((fieldName, fieldType), value) =
   let isUnchanged = case value of
         KirVar name -> M.lookup name narrowing.fieldReads == Just (binding, fieldName)
         _           -> False
       target = DestField { target = KirBindingRef binding, ctor = ctor, fieldName = fieldName }
   in if isUnchanged
         then Nothing
         else Just KirStore { ty = fieldType, dest = target, value = value }

-- | Drops the instructions whose only effect is a result nothing uses, until none is left.
dropUnused :: [KirInstruct] -> [KirInstruct]
dropUnused instructs =
   let used = usedNames instructs
       kept = filter (not . isUnusedResult used) instructs
   in if length kept == length instructs then instructs else dropUnused kept

data UsedNames = UsedNames
   { usedVars   :: S.Set KirName
   , usedLocals :: S.Set KirLocalId
   }

usedNames :: [KirInstruct] -> UsedNames
usedNames instructs =
   let values = L.forFlat (allInstructs instructs) usedValues
   in UsedNames
      { usedVars   = S.fromList [ name | KirVar name <- values ]
      , usedLocals = S.fromList [ localId | KirLocalRef localId <- values ]
      }

isUnusedResult :: UsedNames -> KirInstruct -> Bool
isUnusedResult used = \case
   KirConstruct { dst }                  -> not (dst `S.member` used.usedVars)
   KirField { dst }                      -> not (dst `S.member` used.usedVars)
   KirStore { dest = DestLocal localId } -> not (localId `S.member` used.usedLocals)
   _                                     -> False

-- | The instructions and every instruction inside their branches.
allInstructs :: [KirInstruct] -> [KirInstruct]
allInstructs instructs = L.forFlat instructs $ \instruct ->
   instruct : L.forFlat (instructBranches instruct) (\branch -> allInstructs branch.instructs)

instructBranches :: KirInstruct -> [KirBranch]
instructBranches = \case
   KirMatch { arms, fallback } -> map (.branch) arms ++ maybeToList fallback
   _                           -> []

-- | Where an instruction stores its value.
instructDest :: KirInstruct -> Maybe KirDest
instructDest = \case
   KirStore { dest } -> Just dest
   KirMatch { dest } -> Just dest
   _                 -> Nothing

-- | The binding an instruction writes, or a field of it.
writtenBinding :: KirInstruct -> [KirBindingId]
writtenBinding = \case
   KirAssign { binding } -> [binding]
   instruct -> case instructDest instruct of
      Just (DestBinding binding)                         -> [binding]
      Just DestField { target = KirBindingRef binding } -> [binding]
      _                                                  -> []

-- | The values an instruction uses, without the instructions inside its branches.
usedValues :: KirInstruct -> [KirValue]
usedValues = \case
   KirCall { args }                  -> args
   KirConstruct { args }             -> args
   KirAssign { value }               -> [value]
   KirStore { dest, value }          -> value : destValues dest
   KirSetResource { value }          -> [value]
   KirRemoveResource {}              -> []
   KirSpawn { commands, components } -> commands : map (.value) components
   KirDespawn { commands, entity}    -> [commands, entity]
   KirPanic {}                       -> []
   KirField { src }                  -> [src]
   KirMatch { scrutinee, arms, fallback, dest } ->
      let branches = map (.branch) arms ++ maybeToList fallback
      in scrutinee : map (.value) branches ++ destValues dest

destValues :: KirDest -> [KirValue]
destValues = \case
   DestField { target } -> [target]
   _                    -> []

mapComponent :: (KirValue -> KirValue) -> KirComponent -> KirComponent
mapComponent change given =
   KirComponent
      { ty        = given.ty
      , component = given.component
      , value     = change given.value
      }

-- | The instruction with each value it uses changed, inside its branches too.
mapValues :: (KirValue -> KirValue) -> KirInstruct -> KirInstruct
mapValues change = \case
   KirCall {..}                 -> KirCall { args = map change args, .. }
   KirConstruct {..}            -> KirConstruct { args = map change args, .. }
   KirAssign {..}               -> KirAssign { value = change value, .. }
   KirStore {..}                -> KirStore { dest = mapDest change dest, value = change value, .. }
   KirSetResource {..}          -> KirSetResource { value = change value, .. }
   removal@KirRemoveResource {} -> removal
   panic@KirPanic {}            -> panic
   KirSpawn {..}                -> KirSpawn
      { commands   = change commands
      , components = map (mapComponent change) components
      , ..
      }
   KirDespawn {..}              -> KirDespawn
      { commands = change commands
      , entity   = change entity
      }
   KirField {..}                -> KirField { src = change src, .. }
   KirMatch {..}                -> KirMatch
      { scrutinee = change scrutinee
      , arms      = map (mapArm change) arms
      , fallback  = fmap (mapBranch change) fallback
      , dest      = mapDest change dest
      , ..
      }

mapArm :: (KirValue -> KirValue) -> KirMatchArm -> KirMatchArm
mapArm change arm = KirMatchArm { tag = arm.tag, branch = mapBranch change arm.branch }

mapBranch :: (KirValue -> KirValue) -> KirBranch -> KirBranch
mapBranch change branch = KirBranch
   { instructs = map (mapValues change) branch.instructs
   , value     = change branch.value
   }

mapDest :: (KirValue -> KirValue) -> KirDest -> KirDest
mapDest change = \case
   DestField {..} -> DestField { target = change target, .. }
   other          -> other
