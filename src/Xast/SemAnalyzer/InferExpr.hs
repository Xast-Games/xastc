{-# OPTIONS_GHC -Wno-unused-matches #-}
{-# LANGUAGE LambdaCase #-}
module Xast.SemAnalyzer.InferExpr where

import qualified Data.Map as M
import qualified Data.Set as S

import Control.Applicative ((<|>))
import Control.Monad (foldM, forM_, replicateM, zipWithM, zipWithM_, forM, unless)

import Data.List (mapAccumL)
import Data.Maybe (fromMaybe)

import Xast.AST
import Xast.Error.Types
import Xast.SemAnalyzer.Exhaustive (checkMatchExhaustive, checkUndoubted, lookupDeclaringModule, patOf, typeHead)
import Xast.SemAnalyzer.InferPattern (inferPattern)
import Xast.SemAnalyzer.Monad
import Xast.SemAnalyzer.Query
import Xast.SemAnalyzer.TypeUtils (applyTypes, boolType, compareListElems, compareThenElse, compareTypes, ctorType, genericList, listType, literalType)
import Xast.SemAnalyzer.Types
import Xast.SemAnalyzer.Unify (freshTyVar, generalize, instantiate, resolve, substTyVars, typeOf, unify)

inferType
   :: [Located ImportDef]
   -> Expr Resolved
   -> SemAnalyzer (Expr Typed)
inferType imports expression = case expression of
   ExpLit (ResolvedInfo location maybeResolution) literal -> do
      exprType <- literalType imports literal
      return $ ExpLit (TypedInfo location exprType maybeResolution) literal

   ExpVar (ResolvedInfo location maybeResolution) Nothing name -> do
      localSymbol <- lookupLocal name
      moduleSymbol  <- lookupCurrentModule name
      importedSymbol  <- lookupUnqualifiedSymbol imports name
      exprType <- case localSymbol of
         Just varInfo -> do
            varType     <- resolve varInfo.ty
            fresh <- mapM (const freshTyVar) varInfo.quantified
            return (substTyVars (M.fromList (zip varInfo.quantified fresh)) varType)
         Nothing -> case moduleSymbol <|> importedSymbol of
            Just (SymbolFn _ _ signature)       -> instantiate location signature
            Just (SymbolExternFn _ _ signature) -> instantiate location signature
            _                                   -> do
               errSem (SEUndefinedVar location name)
               return TyInvalid
      return $ ExpVar (TypedInfo location exprType maybeResolution) Nothing name

   ExpVar (ResolvedInfo location maybeResolution) (Just alias) name -> do
      symbol <- lookupQualifiedSymbol imports alias name
      exprType <- case symbol of
         Just (SymbolFn _ _ signature)       -> instantiate location signature
         Just (SymbolExternFn _ _ signature) -> instantiate location signature
         _                                   -> do
            errSem (SEUndefinedVar location name)
            return TyInvalid
      return $ ExpVar (TypedInfo location exprType maybeResolution) (Just alias) name

   ExpCon (ResolvedInfo location maybeResolution) Nothing name -> do
      moduleCtor <- lookupCurrentConstructor name
      importedCtor <- lookupUnqualifiedConstructor imports name
      exprType <- case moduleCtor <|> importedCtor of
         Just symbol -> ctorType location symbol
         Nothing     -> do
            errSem (SEUndefinedCon location name)
            return TyInvalid
      return $ ExpCon (TypedInfo location exprType maybeResolution) Nothing name

   ExpCon (ResolvedInfo location maybeResolution) (Just alias) name -> do
      ctor <- lookupQualifiedConstructor imports alias name
      exprType <- case ctor of
         Just symbol -> ctorType location symbol
         Nothing     -> do
            errSem (SEUndefinedCon location name)
            return TyInvalid
      return $ ExpCon (TypedInfo location exprType maybeResolution) (Just alias) name

   ExpApp {} -> inferApplication imports expression

   ExpTuple (ResolvedInfo location maybeResolution) elements -> do
      typedElements <- mapM (inferType imports) elements
      return $ ExpTuple (TypedInfo location (TyTuple (map typeOf typedElements)) maybeResolution) typedElements

   ExpList (ResolvedInfo location maybeResolution) [] -> do
      exprType <- genericList imports
      return $ ExpList (TypedInfo location exprType maybeResolution) []

   ExpList (ResolvedInfo location maybeResolution) (first:rest) -> do
      typedFirst <- inferType imports first
      typedRest <- mapM (inferType imports) rest
      -- Check inner list types
      forM_ typedRest $ \other ->
         compareListElems
            (exprAnnotation typedFirst).location (typeOf typedFirst)
            (exprAnnotation other).location (typeOf other)
      -- Type of list is defined as `List a`,
      -- where a is a type of the first element
      exprType <- listType imports (typeOf typedFirst)
      return $ ExpList (TypedInfo location exprType maybeResolution) (typedFirst:typedRest)

   ExpIfThen (ResolvedInfo location maybeResolution) (IfThenElse condition thenBranch elseBranch) -> do
      -- Compare `if` type with Bool
      typedCondition <- inferType imports condition
      conditionType <- boolType imports
      compareTypes (exprAnnotation typedCondition).location (typeOf typedCondition) conditionType
      -- Compare `then` and `else` types
      typedThen <- inferType imports thenBranch
      typedElse <- inferType imports elseBranch
      compareThenElse (exprAnnotation typedThen).location (typeOf typedThen) (exprAnnotation typedElse).location (typeOf typedElse)
      -- Type of the whole expression is the type of the `then` block
      return $ ExpIfThen (TypedInfo location (typeOf typedThen) maybeResolution) (IfThenElse typedCondition typedThen typedElse)

   ExpLetIn (ResolvedInfo location maybeResolution) (LetIn bindings body) -> do
      (typedBinds, typedBody) <- typeLetBinds imports bindings body
      return $ ExpLetIn (TypedInfo location (typeOf typedBody) maybeResolution) (LetIn typedBinds typedBody)

   ExpMatch (ResolvedInfo location maybeResolution) (Match scrutinee matches _) -> do
      typedScrutinee <- inferType imports scrutinee
      typedWings <- forM matches $ \(MatchWing pattern branch) -> do
         (typedPattern, patternVars) <- inferPattern imports (typeOf typedScrutinee) pattern
         typedBranch <- withVars patternVars (inferType imports branch)
         return (MatchWing typedPattern typedBranch, typeOf typedBranch)
      exprType <- case typedWings of
         [] -> pure TyInvalid
         ((_, firstType):rest) -> do
            forM_ rest (unify location firstType . snd)
            resolve firstType
      scrutineeType <- resolve (typeOf typedScrutinee)
      isExhaustive <- checkMatchExhaustive location scrutineeType (map (patOf . fst) typedWings)
      return $ ExpMatch (TypedInfo location exprType maybeResolution) (Match typedScrutinee (map fst typedWings) isExhaustive)

   ExpLambda (ResolvedInfo location maybeResolution) lambda ->
      inferLambda imports Nothing location maybeResolution lambda

   ExpRecConstruct (ResolvedInfo location maybeResolution) (RecConstruct bindAlias ctorName assigns) -> do
      maybeSymbol <- case bindAlias of
         Nothing -> do
            moduleCtor <- lookupCurrentConstructor ctorName
            importedCtor <- lookupUnqualifiedConstructor imports ctorName
            return (moduleCtor <|> importedCtor)
         Just alias -> lookupQualifiedConstructor imports alias ctorName

      (exprType, typedAssigns) <- case maybeSymbol of
         Just symbol@(SymbolCtor _ _ (CtorSig owner _ maybeFieldNames _)) -> do
            resType <- ctorType location symbol
            let (fieldTypes, ctorResultTy) = case resType of
                  TyFn params results -> (map (.ty) params, joinResults results)
                  result              -> ([], result)
                fieldTypeOf field = lookup field (zip (fromMaybe [] maybeFieldNames) fieldTypes)
            typedFieldAssigns <- forM assigns $ \(RecAssign fieldName value) -> do
               typedValue <- inferType imports value
               case fieldTypeOf fieldName.node of
                  Just expectedType -> do
                     checkFieldVisible location owner fieldName.node
                     compareTypes location expectedType (typeOf typedValue)
                  Nothing           -> errSem (SEUnknownField location ctorName fieldName.node)
               return $ RecAssign fieldName typedValue
            reportDuplicateFields ctorName assigns
            reportMissingFields location ctorName (fromMaybe [] maybeFieldNames) assigns
            return (ctorResultTy, typedFieldAssigns)

         _ -> do
            errSem (SEUndefinedCon location ctorName)
            typedFieldAssigns <- forM assigns $ \(RecAssign fieldName value) -> do
               typedValue <- inferType imports value
               return $ RecAssign fieldName typedValue
            return (TyInvalid, typedFieldAssigns)

      return $ ExpRecConstruct (TypedInfo location exprType maybeResolution) (RecConstruct bindAlias ctorName typedAssigns)

   ExpRecUpdate (ResolvedInfo location maybeResolution) (RecUpdate base assigns) -> do
      typedBase <- inferType imports base
      baseType  <- resolve (typeOf typedBase)
      fields  <- recordFieldsOf location baseType

      typedAssigns <- forM assigns $ \(RecAssign fieldName value) -> do
         typedValue <- inferType imports value
         case fields of
            Just (recordName, fieldNames, fieldTypes) ->
               case lookup fieldName.node (zip fieldNames fieldTypes) of
                  Just expectedType -> do
                     checkFieldVisible location recordName fieldName.node
                     compareTypes location expectedType (typeOf typedValue)
                  Nothing           -> errSem (SEUnknownField location recordName.name fieldName.node)
            Nothing -> pure ()
         return $ RecAssign fieldName typedValue

      forM_ fields $ \(recordName, _, _) ->
         reportDuplicateFields recordName.name assigns

      return $ ExpRecUpdate (TypedInfo location baseType maybeResolution) (RecUpdate typedBase typedAssigns)

   ExpVarGetter (ResolvedInfo location maybeResolution) baseExpression getter -> do
      typedBaseExpression <- inferType imports baseExpression
      baseType    <- resolve (typeOf typedBaseExpression)
      exprType <- case getter of
         GetField field -> do
            fields <- recordFieldsOf location baseType
            case fields of
               Just (recordName, fieldNames, fieldTypes) ->
                  case lookup field (zip fieldNames fieldTypes) of
                     Just fieldType -> checkFieldVisible location recordName field >> pure fieldType
                     Nothing        -> errSem (SEUnknownField location recordName.name field) >> pure TyInvalid
               Nothing -> pure TyInvalid  -- recordFieldsOf already reported why

         GetTupleField index -> case baseType of
            TyTuple elementTypes 
               | index >= 0 && index < length elementTypes -> 
                  pure $ elementTypes !! index
            TyTuple _ -> do
               errSem (SEInvalidTupleIndex location baseType index)
               return TyInvalid

            _ -> do
               positional <- positionalFieldsOf location baseType
               case positional of
                  Just (typeName, fieldTypes)
                     | index >= 0 && index < length fieldTypes -> do
                        checkPositionalVisible location typeName index
                        return $ fieldTypes !! index
                  Just _ -> do
                     errSem (SEInvalidTupleIndex location baseType index)
                     return TyInvalid
                  _ -> 
                     pure TyInvalid

      return $ ExpVarGetter (TypedInfo location exprType maybeResolution) typedBaseExpression getter

-- | Infers a whole application: an unknown head gets one parameter per argument.
inferApplication :: [Located ImportDef] -> Expr Resolved -> SemAnalyzer (Expr Typed)
inferApplication imports expression = do
   let (headExpression, applications) = applicationSpineInfos expression
   typedHead <- inferType imports headExpression
   headType  <- resolve (typeOf typedHead)
   case (headType, applications) of
      (TyVar _, (firstInfo, _) : _) -> do
         parameterTypes <- mapM (const freshTyVar) applications
         returnType     <- freshTyVar
         unify firstInfo.location headType (functionType (map readOnly parameterTypes) [readOnly returnType])
      _ -> pure ()
   foldM (applyOperand imports) typedHead applications

applyOperand
   :: [Located ImportDef]
   -> Expr Typed                       -- ^ the function so far
   -> (Resolved, Expr Resolved)        -- ^ the application and its argument
   -> SemAnalyzer (Expr Typed)
applyOperand imports typedFunction (ResolvedInfo location maybeResolution, operand) = do
   functionType' <- resolve (typeOf typedFunction)
   let expectedType = case functionType' of
         TyFn (parameter : _) _ -> Just parameter.ty
         _                      -> Nothing
   typedOperand <- inferOperand imports expectedType operand
   exprType <- applyTypes location (typeOf typedFunction) (typeOf typedOperand)
   return $ ExpApp (TypedInfo location exprType maybeResolution) typedFunction typedOperand

-- | A lambda argument is checked against the parameter type, any other is inferred alone.
inferOperand :: [Located ImportDef] -> Maybe Type -> Expr Resolved -> SemAnalyzer (Expr Typed)
inferOperand imports expectedType operand = case operand of
   ExpLambda (ResolvedInfo location maybeResolution) lambda ->
      inferLambda imports expectedType location maybeResolution lambda
   _ -> inferType imports operand

inferLambda
   :: [Located ImportDef]
   -> Maybe Type  -- ^ the expected type
   -> Location
   -> Maybe Resolution
   -> Lambda Resolved
   -> SemAnalyzer (Expr Typed)
inferLambda imports expectedType location maybeResolution (Lambda args body) = do
   expectedParameters <- expectedParametersOf (length args) expectedType
   argTypeVars <- case expectedParameters of
      Just parameters -> pure (map (.ty) parameters)
      Nothing         -> forM args (const freshTyVar)
   let marks = case expectedParameters of
         Just parameters -> zipWith inheritMark (map (.mark) args) (map (.mark) parameters)
         Nothing         -> map (.mark) args

   seedAppliedParameters location argTypeVars args body

   inferred  <- zipWithM (inferPattern imports) argTypeVars (map (.pat) args)
   let (typedPatterns, argVarMaps) = unzip inferred
   zipWithM_ checkUndoubted argTypeVars typedPatterns
   let typedArgs = zipWith LambdaParam marks typedPatterns
   let argVars = M.unions argVarMaps

   typedBody <- withVars argVars (inferType imports body)

   resolvedArgTypes <- mapM resolve argTypeVars
   resolvedBodyType <- resolve (typeOf typedBody)
   expectedMarks    <- expectedResultMarks expectedType
   let markedArgTypes = zipWith MarkedType marks resolvedArgTypes
   let resultMarks    = fromMaybe (inferredResultMarks typedArgs typedBody) expectedMarks
   let exprType       = functionType markedArgTypes (resultSlotsOf resultMarks resolvedBodyType)
   return $ ExpLambda (TypedInfo location exprType maybeResolution) (Lambda typedArgs typedBody)

-- | The expected parameters, if there are as many as in the lambda.
expectedParametersOf :: Int -> Maybe Type -> SemAnalyzer (Maybe [MarkedType])
expectedParametersOf count = \case
   Nothing       -> pure Nothing
   Just expected -> do
      resolved <- resolve expected
      return $ case resolved of
         TyFn parameters _ | length parameters == count -> Just parameters
         _                                              -> Nothing

-- | The marks of the results of the expected function type.
expectedResultMarks :: Maybe Type -> SemAnalyzer (Maybe [Mark])
expectedResultMarks = \case
   Nothing       -> pure Nothing
   Just expected -> do
      resolved <- resolve expected
      return $ case resolved of
         TyFn _ results -> Just (map (.mark) results)
         _              -> Nothing

-- | Without an expected type, a result is @*@ when the body gives back a @*@ parameter by its name.
--   Anything else is described as a plain result, which is always valid.
inferredResultMarks :: [LambdaParam Typed] -> Expr Typed -> [Mark]
inferredResultMarks parameters body =
   case map (markOfName (takenParameters parameters)) (resultParts body) of
      marks | Take `elem` marks -> marks
      _                         -> [Read]

takenParameters :: [LambdaParam Typed] -> S.Set LocalId
takenParameters parameters = S.fromList
   [ localId
   | LambdaParam { mark = Take, pat = PatVar { info = TypedInfo { res = Just (ResLocal localId) } } } <- parameters
   ]

markOfName :: S.Set LocalId -> Expr Typed -> Mark
markOfName taken = \case
   ExpVar { info = TypedInfo { res = Just (ResLocal localId) } } | localId `S.member` taken -> Take
   _ -> Read

-- | A tuple in the result position is a list of results.
resultParts :: Expr a -> [Expr a]
resultParts = \case
   ExpTuple { elements } -> elements
   other                 -> [other]

-- | The result slots of a lambda: one per mark, split out of a tuple if there are several.
resultSlotsOf :: [Mark] -> Type -> [MarkedType]
resultSlotsOf marks bodyType = case (marks, bodyType) of
   ([mark], _)                                             -> [MarkedType mark bodyType]
   (_, TyTuple elements) | length elements == length marks -> zipWith MarkedType marks elements
   _                                                       -> [readOnly bodyType]

-- | An omitted @*@ is taken from the expected parameter; a written one stays.
inheritMark :: Mark -> Mark -> Mark
inheritMark written expected = case written of
   Take -> Take
   Read -> expected

-- | A parameter applied in the body gets as many parameters as its longest application.
seedAppliedParameters
   :: Location
   -> [Type]            -- ^ the type of each lambda parameter
   -> [LambdaParam Resolved]
   -> Expr Resolved
   -> SemAnalyzer ()
seedAppliedParameters location argTypeVars args body =
   forM_ (zip argTypeVars args) $ \(argType, arg) -> case arg.pat of
      PatVar { info = ResolvedInfo { res = Just (ResLocal localId) } } -> do
         let count = longestApplication localId body
         resolved <- resolve argType
         case resolved of
            TyVar _ | count > 0 -> do
               parameterTypes <- replicateM count freshTyVar
               returnType     <- freshTyVar
               unify location resolved (functionType (map readOnly parameterTypes) [readOnly returnType])
            _ -> pure ()
      _ -> pure ()

-- | The most arguments the local name is applied to in the expression.
longestApplication :: LocalId -> Expr Resolved -> Int
longestApplication target expression =
   maximum (applicationLength target expression : map (longestApplication target) (subexpressions expression))

-- | The arguments of the application at the root, if the local name is its head.
applicationLength :: LocalId -> Expr Resolved -> Int
applicationLength target expression = case applicationSpine expression of
   (ExpVar { info = ResolvedInfo { res = Just (ResLocal localId) } }, arguments)
      | localId == target -> length arguments
   _ -> 0

-- | Reports a field of another module's type that its module does not export.
checkFieldVisible :: Location -> QualifiedIdent -> FieldName -> SemAnalyzer ()
checkFieldVisible location recordName fieldName = do
   visible <- fieldVisible recordName fieldName
   unless visible $
      errSem (SEHiddenField location recordName fieldName)

checkPositionalVisible :: Location -> QualifiedIdent -> Int -> SemAnalyzer ()
checkPositionalVisible location typeName index = do
   visible <- positionalVisible typeName
   unless visible $
      errSem (SEHiddenPositionalField location typeName index)

-- | A field given more than once is reported at each of its repeats.
reportDuplicateFields :: CtorName -> [RecAssign Resolved] -> SemAnalyzer ()
reportDuplicateFields ctorName assigns =
   forM_ (repeatedAssigns assigns) $ \assign ->
      errSem (SEDuplicateField assign.name.location ctorName assign.name.node)

-- | The assignments of a field that an earlier assignment already named.
repeatedAssigns :: [RecAssign a] -> [RecAssign a]
repeatedAssigns assigns =
   let (_, flagged) = mapAccumL noteAssign S.empty assigns
   in [assign | (assign, True) <- flagged]

-- | Remembers the field of an assignment and tells whether it was named before.
noteAssign :: S.Set FieldName -> RecAssign a -> (S.Set FieldName, (RecAssign a, Bool))
noteAssign seen assign =
   let fieldName = assign.name.node
       seenBefore = S.member fieldName seen
   in (S.insert fieldName seen, (assign, seenBefore))

-- | Fields of a constructor that no assignment names.
reportMissingFields
   :: Location
   -> CtorName
   -> [FieldName]       -- ^ every field of the constructor
   -> [RecAssign Resolved]
   -> SemAnalyzer ()
reportMissingFields location ctorName declared assigns = do
   let given = map (.name.node) assigns
   let missing = filter (`notElem` given) declared
   unless (null missing) $
      errSem (SEMissingFields location ctorName missing)

-- | The record type, its field names and their types here.
recordFieldsOf 
   :: Location 
   -> Type 
   -> SemAnalyzer (Maybe (QualifiedIdent, [FieldName], [Type]))
recordFieldsOf location recordType = case typeHead recordType of
   Nothing -> do
      errSem (SENotARecordType location recordType)
      return Nothing

   Just qualified -> do
      -- a record type shares its name with its constructor
      let ctorName = qualified.name
      declared <- lookupDeclaringModule qualified
      case declared >>= asConstructor of
         Just symbol@(SymbolCtor _ _ (CtorSig _ _ (Just fieldNames) _)) -> do
            case declared >>= asType of
               Just (SymbolType _ (TypeSig ctors _ _ _ _)) | S.size ctors > 1 -> do
                  errSem (SEAmbiguousFieldAccess RecordField location ctorName (S.toList (S.delete ctorName ctors)))
                  return Nothing
                  
               _ -> do
                  resType <- ctorType location symbol
                  let (fieldTypes, ctorResultTy) = case resType of
                        TyFn params results -> (map (.ty) params, joinResults results)
                        result              -> ([], result)
                  unify location ctorResultTy recordType
                  resolvedFieldTypes <- mapM resolve fieldTypes
                  return $ Just (qualified, fieldNames, resolvedFieldTypes)
         
         _ -> do
            errSem (SENotARecordType location recordType)
            return Nothing

-- | The tuple type, its field indices and their types here.
positionalFieldsOf
   :: Location 
   -> Type 
   -> SemAnalyzer (Maybe (QualifiedIdent, [Type]))
positionalFieldsOf location tupleType = case typeHead tupleType of
   Nothing -> do
      errSem (SENotATupleType location tupleType)
      return Nothing

   Just qualified -> do
      let ctorName = qualified.name
      declared <- lookupDeclaringModule qualified
      case declared >>= asConstructor of
         Just symbol@(SymbolCtor _ _ (CtorSig _ _ Nothing _)) -> do
            case declared >>= asType of
               Just (SymbolType _ (TypeSig ctors _ _ _ _)) | S.size ctors > 1 -> do
                  errSem (SEAmbiguousFieldAccess TupleField location ctorName (S.toList (S.delete ctorName ctors)))
                  return Nothing

               _ -> do
                  resType <- ctorType location symbol
                  let (fieldTypes, ctorResultTy) = case resType of
                        TyFn params results -> (map (.ty) params, joinResults results)
                        result              -> ([], result)
                  unify location ctorResultTy tupleType
                  resolvedFieldTypes <- mapM resolve fieldTypes
                  return $ Just (qualified, resolvedFieldTypes)

         _ -> do
            errSem (SENotATupleType location tupleType)
            return Nothing

typeLetBinds
   :: [Located ImportDef]
   -> [Let Resolved]
   -> Expr Resolved
   -> SemAnalyzer ([Let Typed], Expr Typed)
typeLetBinds imports [] body = ([],) <$> inferType imports body
typeLetBinds imports (Let pattern value : rest) body = do
   typedValue  <- inferType imports value
   (typedPattern, patternVars) <- inferPattern imports (typeOf typedValue) pattern
   checkUndoubted (typeOf typedValue) typedPattern
   -- every name the pattern binds, e.g. both `g` and `h` in `let (g, h) = …`
   generalizedVars <- mapM generalizeVar patternVars

   (typedRest, typedBody) <- withVars generalizedVars (typeLetBinds imports rest body)
   return (Let typedPattern typedValue : typedRest, typedBody)

-- | Makes a let-bound name polymorphic in the type variables only it uses,
--   e.g. @g : fn(t0) -> t0@ becomes @∀t0. fn(t0) -> t0@.
generalizeVar :: VarInfo -> SemAnalyzer VarInfo
generalizeVar varInfo = do
   quantifiedVars <- generalize varInfo.ty
   return varInfo { quantified = quantifiedVars }
