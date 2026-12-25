{-# LANGUAGE LambdaCase #-}
module Xast.Lowerer.Expr where

import qualified Data.Map as M

import Control.Monad (when, unless, forM)
import Control.Monad.State (gets)

import Data.Maybe (isJust)


import Xast.AST
import {-# SOURCE #-} Xast.Lowerer.Match (lowerMatchTo)
import Xast.Lowerer.Monad (Lowerer, freshKirName, freshKirLocalId)
import Xast.Lowerer.Mono (monoType, mangleCtor, ctorResultTy, requestIntrinsic, requestFunction)
import Xast.Lowerer.Types
import Xast.Utils.Generic (todoAt__, unreachableWith)
import Xast.Utils.List (forFlat)

lowerExpr 
   :: M.Map LocalId KirValue 
   -> Expr LivenessAnalyzed 
   -> Lowerer ([KirInstruct], KirValue)
lowerExpr env expr = case expr of
   ExpLit _ lit -> pure ([], KirConst (TagLit lit))

   ExpCon info _ ident -> do
      resultType <- monoType info.ty
      lowerConstruct resultType info ident []

   ExpTuple _ [single] -> lowerExpr env single
   ExpTuple info elements -> do
      lowered   <- forM elements $ lowerExpr env
      tupleType <- monoType info.ty
      dst       <- freshKirName

      let ctorName = case tupleType of
            TyCon qualified -> qualified.name
            _ -> unreachableWith "tuple mono-type is not TyCon"

      let construct = KirConstruct
            { ty   = tupleType
            , ctor = ctorName
            , args = map snd lowered
            , dst  = dst
            }

      let instructions = forFlat lowered fst ++ [construct]

      return (instructions, KirVar dst)

   ExpVar info _ ident ->
      case info.res of
         Just (ResLocal localId) ->
            case M.lookup localId env of
               Just value -> pure ([], value)
               Nothing -> unreachableWith ("unbound local variable " ++ show ident)
         Just (ResFunction _)       -> functionAsValue info ident
         Just (ResExternFunction _) -> functionAsValue info ident
         _ -> unreachableWith ("variable " ++ show ident ++ " is not resolved to a value")

   ExpApp info _ _ -> do
      let (callee, args) = applicationSpine expr
      lowered <- mapM (lowerExpr env) args
      let argInstrs = concatMap fst lowered
      let argValues = map snd lowered
      resultType <- monoType info.ty

      (instrs, value) <- case callee of
         ExpCon calleeInfo _ ident -> lowerConstruct resultType calleeInfo ident argValues
         ExpVar calleeInfo _ ident -> lowerCall resultType calleeInfo ident argValues
         _ -> todoAt__ info.location.pos "calling anything but a named function"
      pure (argInstrs ++ instrs, value)

   ExpMatch info match -> do
      resultType <- monoType info.ty
      result <- freshKirLocalId
      instrs <- lowerMatchTo env resultType (DestLocal result) match
      pure (instrs, KirLocalRef result)

   ExpLetIn _ letIn -> do
      (bindInstrs, env') <- lowerLetBindings env letIn.bindings
      (bodyInstrs, bodyVal) <- lowerExpr env' letIn.bindExpr
      pure (bindInstrs ++ bodyInstrs, bodyVal)

   unsupportedExpr ->
      todoAt__ (exprAnnotation unsupportedExpr).location.pos (unsupportedDescription unsupportedExpr)

-- | A function named where a value is expected, e.g. an argument of another function.
functionAsValue :: LivenessAnalyzed -> Ident -> a
functionAsValue info ident =
   todoAt__ info.location.pos ("function `" ++ show ident ++ "` used as a value")

-- | What the lowerer cannot handle yet, named for the user.
unsupportedDescription :: Expr a -> String
unsupportedDescription = \case
   ExpIfThen {}       -> "lowering of `if`"
   ExpList {}         -> "lowering of lists"
   ExpLambda {}       -> "lowering of lambdas"
   ExpRecConstruct {} -> "lowering of record construction"
   ExpRecUpdate {}    -> "lowering of record update"
   ExpVarGetter {}    -> "lowering of field access"
   _                  -> "lowering of this kind of expression"

-- | A constructor applied to all its fields.
lowerConstruct
   :: Type          -- ^ the monomorphic type built
   -> LivenessAnalyzed     -- ^ of the constructor
   -> CtorName
   -> [KirValue]    -- ^ the fields
   -> Lowerer ([KirInstruct], KirValue)
lowerConstruct builtType info name fields = do
   when (isFunctionType builtType) $
      todoAt__ info.location.pos ("partial application of constructor `" ++ show name ++ "`")
   unless (isJust info.res) $
      unreachableWith ("unresolved constructor " ++ show name)
   dst <- freshKirName
   let construct = KirConstruct
         { ty   = builtType
         , ctor = mangleCtor (ctorResultTy info.ty) name
         , args = fields
         , dst  = dst
         }
   pure ([construct], KirVar dst)

-- | A function call, or an intrinsic call.
lowerCall
   :: Type          -- ^ the monomorphic result type
   -> LivenessAnalyzed     -- ^ of the callee
   -> FunctionName
   -> [KirValue]    -- ^ the arguments
   -> Lowerer ([KirInstruct], KirValue)
lowerCall resultType info name args = do
   resultName <- freshKirName
   intrinsic <- lookupIntrinsic info.res
   callee <- case intrinsic of
      Just decl -> intrinsicCallee decl info resultType
      Nothing   -> functionCallee info.res name info.ty
   let call = KirCall resultType callee args (Just resultName)
   pure ([call], KirVar resultName)

-- | The name of a called function: prefixed with its declaring module, like
--   its definition, and for a generic function, with its types here.
--   Extern functions keep their own name.
functionCallee
   :: Maybe Resolution
   -> FunctionName
   -> Type  -- ^ callee type here, e.g. @fn(Option Int) -> Bool@
   -> Lowerer KirName
functionCallee resolution name calleeType = case resolution of
   Just (ResFunction functionId) -> gets (M.lookup functionId . (.functionModules)) >>= \case
      Just module' ->
         let qualified = QualifiedIdent { moduleName = Just module', name = name }
         in requestFunction qualified calleeType
      Nothing -> unreachableWith ("no module for function " ++ show name)
   _ -> pure (KirName name.inner)

-- | The callee's @Intrinsic declaration, if it has one.
lookupIntrinsic :: Maybe Resolution -> Lowerer (Maybe IntrinsicDecl)
lookupIntrinsic = \case
   Just (ResExternFunction externId) -> gets (M.lookup externId . (.intrinsics))
   _                                 -> pure Nothing

-- | The instance name for a fully applied intrinsic call.
intrinsicCallee
   :: IntrinsicDecl
   -> LivenessAnalyzed  -- ^ of the callee; its type here is e.g. @fn(Int, Int) -> Int@
   -> Type           -- ^ monomorphic result type
   -> Lowerer KirName
intrinsicCallee decl info resultType = do
   when (isFunctionType resultType) $
      todoAt__ info.location.pos ("partial application of intrinsic `" ++ show decl.name.name ++ "`")
   requestIntrinsic decl info.ty

isFunctionType :: Type -> Bool
isFunctionType (TyFn {}) = True
isFunctionType _         = False

lowerLetBindings
   :: M.Map LocalId KirValue
   -> [Let LivenessAnalyzed]
   -> Lowerer ([KirInstruct], M.Map LocalId KirValue)
lowerLetBindings env [] = pure ([], env)
lowerLetBindings env (Let pat value : rest) = do
   (valInstrs, val) <- lowerExpr env value
   
   case pat of
      PatVar info ident ->
         case info.res of
            Just (ResLocal localId) -> do
               (restInstrs, env') <- lowerLetBindings (M.insert localId val env) rest
               pure (valInstrs ++ restInstrs, env')
            _ -> unreachableWith ("unresolved let binding " ++ show ident)

      PatWildcard _ -> do
         (restInstrs, env') <- lowerLetBindings env rest
         pure (valInstrs ++ restInstrs, env')

      _ -> todoAt__ (patAnnotation pat).location.pos "destructuring patterns in `let`"
