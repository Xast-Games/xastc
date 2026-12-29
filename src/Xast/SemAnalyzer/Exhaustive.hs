{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
module Xast.SemAnalyzer.Exhaustive where

import qualified Data.Set as S
import qualified Data.Text as T
import qualified Xast.Utils.List as L

import Control.Monad (forM, forM_, unless)

import Data.Foldable (toList)
import Data.Function (on)
import Data.List (inits, nubBy)
import Data.Maybe (mapMaybe)
import Data.Text (Text)

import Xast.AST
import Xast.Error.Types
import Xast.SemAnalyzer.Monad
import Xast.SemAnalyzer.Query
import Xast.SemAnalyzer.Types
import Xast.SemAnalyzer.Unify (resolve)
import Xast.Utils.Generic ((|>))

-- #### Exhaustiveness ####
-- Usefulness of a wildcard row (Maranget, "Warnings for pattern matching"):
-- a match is exhaustive when no value escapes all its rows.

typeHead :: Type -> Maybe QualifiedIdent
typeHead = \case
   TyCon qualified -> Just qualified
   TyApp func _    -> typeHead func
   _               -> Nothing

patOf :: MatchWing a -> Pattern a
patOf (MatchWing pat _) = pat

-- | A pattern reduced to what coverage depends on: variables are wildcards.
data Space
   = Anything
   | Built
      { shape      :: Shape
      , fieldTypes :: [Type]   -- ^ e.g. @[Shape]@ for @Some Triangle@
      , fields     :: [Space]
      }

-- | What a pattern tests at the top.
data Shape
   = ShapeCtor CtorName
   | ShapeLit Literal
   | ShapeTuple Int
   | ShapeList Int  -- ^ a list of exactly this length
   deriving Eq

-- | The values a column can hold.
data Signature
   = Closed [(Shape, Int)]  -- ^ every constructor with its arity, e.g. @True@, @False@
   | Open [(Shape, Int)]    -- ^ a @NonExhaustive type: only a wildcard covers it
   | Unbounded              -- ^ literals, lists, generics: only a wildcard covers every value

-- | A value that no row matches, e.g. @Some Square@.
data Witness
   = AnyValue
   | BuiltValue
      { shape  :: Shape
      , fields :: [Witness]
      }

-- | One value per column that no row matches.
type Uncovered = [Witness]

-- | Checks one @match@: reports uncovered values, and tells whether every value is covered.
checkMatchExhaustive :: Location -> Type -> [Pattern Typed] -> SemAnalyzer Bool
checkMatchExhaustive location scrutineeType patterns =
   checkRows location [scrutineeType] (map armRow patterns)

-- | A @match@ arm as a row of one column, located at its pattern.
armRow :: Pattern Typed -> Located [Pattern Typed]
armRow pattern' = Located
   { location = (patAnnotation pattern').location
   , node     = [pattern']
   }

-- | Checks the clauses of a function or system, one column per parameter.
checkClausesExhaustive
   :: Location                     -- ^ where missing cases are reported
   -> [Type]                       -- ^ the type of each parameter
   -> [Located [Pattern Typed]]    -- ^ one row per clause, located where its warning goes
   -> SemAnalyzer Bool
checkClausesExhaustive = checkRows

-- | Checks a @let@ or lambda parameter pattern: with no other arm, it must match every value.
checkUndoubted
   :: Type           -- ^ the type of the bound value
   -> Pattern Typed
   -> SemAnalyzer ()
checkUndoubted boundType pattern' = do
   invalid <- anyInvalid [boundType] [[pattern']]
   -- an invalid type means an earlier error is already reported
   unless invalid $ do
      missing <- uncovered [boundType] [[toSpace pattern']]
      unless (null missing) $
         errSem SEDoubtfulPattern
            { location     = (patAnnotation pattern').location
            , missingCases = map renderVector missing
            }

checkRows
   :: Location
   -> [Type]                       -- ^ the type of each column
   -> [Located [Pattern Typed]]    -- ^ one row per arm or clause
   -> SemAnalyzer Bool
checkRows location columnTypes rows = do
   invalid <- anyInvalid columnTypes (map (.node) rows)
   if invalid then
      -- an earlier error is already reported
      pure False
   else do
      let spaceRows = map toSpaceRow rows
          spaces = map (.node) spaceRows
      reportUnreachable columnTypes spaceRows
      missing <- uncovered columnTypes spaces
      case missing of
         [] -> pure True
         witnesses -> do
            errSem (SENonExhaustiveMatch location (map renderVector witnesses))
            return False

-- #### Reachability ####

-- | Warns about every row that matches nothing the rows before it do not.
reportUnreachable
   :: [Type]              -- ^ the type of each column
   -> [Located [Space]]   -- ^ rows, in order
   -> SemAnalyzer ()
reportUnreachable columnTypes rows = do
   let patternRows = map (.node) rows
       earlierRows = inits patternRows
   forM_ (zip earlierRows rows) $ \(earlier, row) -> do
      reachable <- useful columnTypes earlier row.node
      unless reachable $
         warnSem (SWUnreachableClause row.location)

-- | Whether some value matches the row and none of the earlier rows.
useful
   :: [Type]      -- ^ the type of each column
   -> [[Space]]   -- ^ the earlier rows
   -> [Space]     -- ^ the row in question
   -> SemAnalyzer Bool
useful [] earlier [] =
   pure (null earlier)
useful (_ : restTypes) earlier (Built { shape, fieldTypes, fields } : rest) =
   useful (fieldTypes ++ restTypes) (specialize shape (length fieldTypes) earlier) (fields ++ rest)
useful (columnType : restTypes) earlier (Anything : rest) = do
   signature <- signatureOf columnType
   let heads = headShapes earlier
   case signature of
      -- the earlier rows name every constructor, so the row must add to one of them
      Closed ctors | allNamed (map fst heads) ctors ->
         usefulUnderAny restTypes earlier rest heads
      _ -> useful restTypes (defaultRows earlier) rest
-- a row of the wrong width is reported elsewhere
useful _ _ _ =
   pure True

-- | Whether a wildcard followed by @rest@ is useful for one of the constructors.
usefulUnderAny
   :: [Type]              -- ^ the types of the columns after the wildcard
   -> [[Space]]           -- ^ the earlier rows
   -> [Space]             -- ^ the row after the wildcard
   -> [(Shape, [Type])]   -- ^ the constructors, with the types of their fields
   -> SemAnalyzer Bool
usefulUnderAny restTypes earlier rest = \case
   [] -> pure False
   (shape, fieldTypes) : others -> do
      let arity = length fieldTypes
      found <- useful
         (fieldTypes ++ restTypes)
         (specialize shape arity earlier)
         (replicate arity Anything ++ rest)
      if found
         then pure True
         else usefulUnderAny restTypes earlier rest others

anyInvalid :: [Type] -> [[Pattern Typed]] -> SemAnalyzer Bool
anyInvalid columnTypes rows = do
   let patternTypes = L.forFlat (concat rows) $ \pattern' ->
         pattern' |> toList |> map (.ty)
   resolvedTypes <- mapM resolve (columnTypes ++ patternTypes)
   return (any containsInvalid resolvedTypes)

containsInvalid :: Type -> Bool
containsInvalid = \case
   TyInvalid           -> True
   TyApp func arg      -> containsInvalid func || containsInvalid arg
   TyTuple elements    -> any containsInvalid elements
   TyFn params results -> any containsInvalid (functionTypes params results)
   _                   -> False

toSpaceRow :: Located [Pattern Typed] -> Located [Space]
toSpaceRow = fmap (map toSpace)

toSpace :: Pattern Typed -> Space
toSpace = \case
   PatVar _ _             -> Anything
   PatWildcard _          -> Anything
   PatLit _ literal       -> Built { shape = ShapeLit literal, fieldTypes = [], fields = [] }
   PatTuple _ [single]    -> toSpace single
   PatTuple _ elements    -> builtFrom (ShapeTuple (length elements)) elements
   PatList _ elements     -> builtFrom (ShapeList (length elements)) elements
   PatCon _ ctorName args -> builtFrom (ShapeCtor ctorName) args

builtFrom :: Shape -> [Pattern Typed] -> Space
builtFrom shape subPatterns = Built
   { shape      = shape
   , fieldTypes = map patType subPatterns
   , fields     = map toSpace subPatterns
   }

-- | The values that no row matches.
uncovered
   :: [Type]     -- ^ the type of each column
   -> [[Space]]  -- ^ rows, in order
   -> SemAnalyzer [Uncovered]
uncovered [] rows
   | null rows = pure [[]]
   | otherwise = pure []
uncovered (columnType : restTypes) rows = do
   signature <- signatureOf columnType
   let heads = headShapes rows
   let named = map fst heads
   case signature of
      -- every constructor is named: each one is checked on its own
      Closed ctors | allNamed named ctors -> splitByHeads restTypes rows heads

      Closed ctors | not (null heads) ->
         uncoveredIncomplete restTypes rows heads (unnamedWitnesses named ctors)

      -- naming every constructor does not cover the type, so a wildcard is required
      Open ctors | not (null heads) ->
         uncoveredIncomplete restTypes rows heads (missingFromOpen named ctors)

      -- no constructor is named, or there are too many values to name
      _ -> do
         others <- uncovered restTypes (defaultRows rows)
         return (prependEach [AnyValue] others)

-- | The uncovered values when the first column's heads do not cover it on their own.
uncoveredIncomplete
   :: [Type]              -- ^ the types of the columns after the first
   -> [[Space]]           -- ^ rows, in order
   -> [(Shape, [Type])]   -- ^ the heads of the first column
   -> [Witness]           -- ^ first values that no head matches
   -> SemAnalyzer [Uncovered]
uncoveredIncomplete restTypes rows heads unnamed = do
   others <- uncovered restTypes (defaultRows rows)
   if null others then
      -- wildcard rows match under every head too, so the heads leave nothing uncovered
      pure []
   else do
      byHeads <- splitByHeads restTypes rows heads
      return (byHeads ++ prependEach unnamed others)

-- | Every constructor of a signature is at the head of some row.
allNamed :: [Shape] -> [(Shape, Int)] -> Bool
allNamed named ctors = ctors
   |> all (\(shape, _) -> shape `elem` named)

unnamedCtors :: [Shape] -> [(Shape, Int)] -> [(Shape, Int)]
unnamedCtors named ctors = ctors
   |> filter (\(shape, _) -> shape `notElem` named)

-- | A value of each constructor that no row names, e.g. @Some _@.
unnamedWitnesses :: [Shape] -> [(Shape, Int)] -> [Witness]
unnamedWitnesses named ctors = ctors
   |> unnamedCtors named
   |> map anyValueOf

-- | The value a constructor builds from any fields.
anyValueOf :: (Shape, Int) -> Witness
anyValueOf (shape, arity) = BuiltValue { shape = shape, fields = replicate arity AnyValue }

-- | What a wildcard of an open type stands for: the unnamed constructors, or any value when all are named.
missingFromOpen :: [Shape] -> [(Shape, Int)] -> [Witness]
missingFromOpen named ctors = case unnamedWitnesses named ctors of
   []        -> [AnyValue]
   witnesses -> witnesses

-- | The distinct shapes at the head of the rows, with the types of their fields.
headShapes :: [[Space]] -> [(Shape, [Type])]
headShapes rows =
   let heads = L.forMaybe rows $ \case
         Built shape fieldTypes _ : _ -> Just (shape, fieldTypes)
         _                            -> Nothing
   in nubBy ((==) `on` fst) heads

-- | Checks the values built by each head shape separately.
splitByHeads :: [Type] -> [[Space]] -> [(Shape, [Type])] -> SemAnalyzer [Uncovered]
splitByHeads restTypes rows heads = do
   missingByHead <- forM heads $ \(shape, fieldTypes) -> do
      let arity = length fieldTypes
      missing <- uncovered (fieldTypes ++ restTypes) (specialize shape arity rows)
      return (map (rebuild shape arity) missing)
   return (concat missingByHead)

-- | The rows that match a value built by @shape@, with its fields as new columns.
specialize :: Shape -> Int -> [[Space]] -> [[Space]]
specialize shape arity = mapMaybe $ \case
   Built rowShape _ rowFields : rest | rowShape == shape ->
      Just (take arity (rowFields ++ repeat Anything) ++ rest)
   Anything : rest -> Just (replicate arity Anything ++ rest)
   _ -> Nothing

-- | The rows that match a value no other row names, without their first column.
defaultRows :: [[Space]] -> [[Space]]
defaultRows = mapMaybe $ \case
   Anything : rest -> Just rest
   _               -> Nothing

-- | Folds the first @arity@ witnesses back into the value built by @shape@.
rebuild :: Shape -> Int -> Uncovered -> Uncovered
rebuild shape arity witnesses =
   let (fieldWitnesses, rest) = splitAt arity witnesses
   in BuiltValue { shape = shape, fields = fieldWitnesses } : rest

-- | Puts each of @firsts@ in front of every uncovered vector.
prependEach :: [Witness] -> [Uncovered] -> [Uncovered]
prependEach firsts vectors = [first : vector | first <- firsts, vector <- vectors]

signatureOf :: Type -> SemAnalyzer Signature
signatureOf columnType = resolve columnType >>= \case
   TyTuple [single] -> signatureOf single
   TyTuple elements -> pure (Closed [(ShapeTuple (length elements), length elements)])
   resolved -> case typeHead resolved of
      Nothing        -> pure Unbounded
      Just qualified -> userTypeSignature qualified

-- | The constructors of a declared type; extern types are unbounded.
userTypeSignature :: QualifiedIdent -> SemAnalyzer Signature
userTypeSignature qualified = lookupDeclaringModule qualified >>= \case
   Just symbol | Just typeSignature <- typeSignatureOf symbol -> do
      ctors <- forM (S.toList typeSignature.ctors) $ \ctorName -> do
         arity <- ctorArity qualified ctorName
         return (ShapeCtor ctorName, arity)
      return $ if typeSignature.nonExhaustive then Open ctors else Closed ctors
   _ -> pure Unbounded

typeSignatureOf :: SymbolInfo -> Maybe TypeSig
typeSignatureOf = \case
   SymbolType _ typeSignature         -> Just typeSignature
   SymbolTypeCtor _ typeSignature _ _ -> Just typeSignature
   _                                  -> Nothing

-- | The number of fields of a constructor, declared in the module of its type.
ctorArity :: QualifiedIdent -> CtorName -> SemAnalyzer Int
ctorArity typeName ctorName =
   let qualifiedCtor = QualifiedIdent { moduleName = typeName.moduleName, name = ctorName }
   in lookupDeclaringModule qualifiedCtor >>= \case
      Just (SymbolCtor _ _ ctorSignature)       -> pure (length ctorSignature.fields)
      Just (SymbolTypeCtor _ _ _ ctorSignature) -> pure (length ctorSignature.fields)
      _                                         -> pure 0

-- | Looks a name up in the module that declares it, or in the current module
--   when that is not known.
lookupDeclaringModule :: QualifiedIdent -> SemAnalyzer (Maybe SymbolInfo)
lookupDeclaringModule qualified = case qualified.moduleName of
   Just module' -> lookupInModule module' qualified.name
   Nothing      -> lookupCurrentModule qualified.name

-- | An uncovered value as source, one column as is, several as a tuple,
--   e.g. @(True, True)@.
renderVector :: [Witness] -> Text
renderVector = \case
   [single] -> renderWitness single
   columns  -> "(" <> T.intercalate ", " (map renderWitness columns) <> ")"

renderWitness :: Witness -> Text
renderWitness = \case
   AnyValue -> "_"
   BuiltValue (ShapeCtor ctorName) [] -> ctorName.inner
   BuiltValue (ShapeCtor ctorName) fields ->
      T.unwords (ctorName.inner : map renderField fields)
   BuiltValue (ShapeTuple _) fields ->
      "(" <> T.intercalate ", " (map renderWitness fields) <> ")"
   BuiltValue (ShapeList _) fields ->
      "[" <> T.intercalate ", " (map renderWitness fields) <> "]"
   BuiltValue (ShapeLit literal) _ -> T.pack (show literal)

-- | A constructor argument, in parentheses when it has fields, e.g. @(Some _)@.
renderField :: Witness -> Text
renderField witness = case witness of
   BuiltValue (ShapeCtor _) (_ : _) -> "(" <> renderWitness witness <> ")"
   _                                -> renderWitness witness
