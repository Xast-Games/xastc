{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-unused-matches #-}
module Xast.SemAnalyzer.InferPattern where

import qualified Data.Map as M

import Control.Applicative ((<|>))
import Control.Monad (zipWithM)

import Xast.AST
import Xast.Error.Types
import Xast.SemAnalyzer.IntBounds (checkLiteralBounds)
import Xast.SemAnalyzer.Monad
import Xast.SemAnalyzer.Query
import Xast.SemAnalyzer.TypeUtils (ctorType, listType, literalType)
import Xast.SemAnalyzer.Types
import Xast.SemAnalyzer.Unify (freshTyVar, freshVarId, unify)
import Xast.Utils.Generic (unreachableWith)

inferPattern
   :: [Located ImportDef]
   -> Type
   -> Pattern Resolved
   -> SemAnalyzer (Pattern Typed, M.Map Ident VarInfo)
inferPattern imports ty pattern = case pattern of
   PatVar (ResolvedInfo location maybeResolution) name -> do
      varId <- freshVarId
      return (PatVar (TypedInfo location ty maybeResolution) name, M.singleton name (VarInfo ty varId []))

   PatWildcard (ResolvedInfo location maybeResolution) ->
      pure (PatWildcard (TypedInfo location ty maybeResolution), M.empty)

   PatLit (ResolvedInfo location maybeResolution) literal -> do
      checkLiteralBounds literal location
      literalTy <- literalType imports literal
      unify location ty literalTy
      return (PatLit (TypedInfo location ty maybeResolution) literal, M.empty)

   PatList (ResolvedInfo location maybeResolution) patterns -> do
      elementTypeVar <- freshTyVar
      patternListType <- listType imports elementTypeVar
      unify location ty patternListType
      inferred <- mapM (inferPattern imports elementTypeVar) patterns
      let (typedPatterns, varMaps) = unzip inferred
      return (PatList (TypedInfo location ty maybeResolution) typedPatterns, M.unions varMaps)

   PatTuple (ResolvedInfo location maybeResolution) patterns -> do
      elementTypeVars <- mapM (const freshTyVar) patterns
      unify location ty (TyTuple elementTypeVars)
      inferred <- zipWithM (inferPattern imports) elementTypeVars patterns
      let (typedPatterns, varMaps) = unzip inferred
      return (PatTuple (TypedInfo location ty maybeResolution) typedPatterns, M.unions varMaps)

   PatCon (ResolvedInfo location maybeResolution) ctorIdent patterns -> do
      moduleCtor <- lookupCurrentConstructor ctorIdent
      importedCtor <- lookupUnqualifiedConstructor imports ctorIdent
      case moduleCtor <|> importedCtor of
         Nothing -> do
            inferred <- mapM (inferPattern imports TyInvalid) patterns
            let typedPatterns = map fst inferred
            return (PatCon (TypedInfo location TyInvalid maybeResolution) ctorIdent typedPatterns, M.empty)

         Just symbol@(SymbolCtor _ ctorId _) -> do
            let maybeResolution' = Just (ResConstructor ctorId)
            resultTy <- ctorType location symbol
            let (expectedFieldTys, ctorResultTy) = case resultTy of
                  TyFn params results -> (map (.ty) params, joinResults results)
                  result              -> ([], result)

            unify location ty ctorResultTy

            if length patterns /= length expectedFieldTys
               then do
                  errSem (SECtorArityMismatch location ctorIdent (length expectedFieldTys) (length patterns))
                  inferred <- mapM (inferPattern imports TyInvalid) patterns
                  let typedPatterns = map fst inferred
                  return (PatCon (TypedInfo location ctorResultTy maybeResolution') ctorIdent typedPatterns, M.empty)
               else do
                  inferred <- zipWithM (inferPattern imports) expectedFieldTys patterns
                  let (typedPatterns, varMaps) = unzip inferred
                  return (PatCon (TypedInfo location ctorResultTy maybeResolution') ctorIdent typedPatterns, M.unions varMaps)

         Just invalid ->
            unreachableWith $ "Invalid constructor symbol at " ++ show location ++ ": " ++ show invalid
