{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE LambdaCase #-}
module Xast.Lowerer.Definition where

import qualified Data.Map as M

import Control.Monad (forM, when)

import Data.Maybe (isJust)

import Xast.AST
import Xast.Lowerer.Match (lowerMatchTo, patTy)
import Xast.Lowerer.Monad (Lowerer, freshKirLocalId)
import Xast.Lowerer.Mono (monoType)
import Xast.Lowerer.Types
import Xast.Utils.Generic (todoAt__, unreachableWith)

lowerSystem :: Module -> SystemImpl LivenessAnalyzed -> Lowerer KirSystem
lowerSystem module' impl = do
   when (isJust impl.with) $
      todoAt__ impl.location.pos "`with` entities in systems"

   when (length impl.entities /= 1) $
      todoAt__ impl.location.pos "systems over no entity or over several entities"

   let EntityPattern rawBindings = head impl.entities
   let mkBinding bindingId (EntPatBinding pattern' access) =
         (bindingId, KirBinding
            { bindType   = patTy pattern'
            , bindSrc    = SrcEntity
            , bindAccess = access
            })

   indexedBindings <- forM (zipWith mkBinding (map KirBindingId [0..]) rawBindings) $ \(bindingId, binding) -> do
      bindingType <- monoType binding.bindType
      return (bindingId, binding { bindType = bindingType })
   let env = M.fromList
         [ (localId, KirBindingRef bindingId)
         | (bindingId, (pattern', _)) <- zip (map fst indexedBindings) (map (\(EntPatBinding entityPattern access) -> (entityPattern, access)) rawBindings)
         , Just (ResLocal localId) <- [(patAnnotation pattern').res]
         ]

   (target, targetTy) <- case [(bindingId, binding.bindType) | (bindingId, binding) <- indexedBindings, binding.bindAccess == AccessWrite] of
      [pair] -> pure pair
      _      -> todoAt__ impl.location.pos "systems that do not write exactly one binding"

   bodyInstrs <- case impl.body of
      ExpMatch _ match -> lowerMatchTo env targetTy (DestBinding target) match
      _ -> todoAt__ impl.location.pos "system bodies other than a `match`"

   let name = KirName (namespacedName module' impl.name)
   let bindings = map snd indexedBindings
   let body = KirBlock { instructs = bodyInstrs, term = KirReturn Nothing }

   return KirSystem {..}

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
