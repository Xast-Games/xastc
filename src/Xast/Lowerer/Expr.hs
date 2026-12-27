{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
module Xast.Lowerer.Expr where

import qualified Data.Map as M

import Control.Monad (when, unless, forM, foldM)
import Control.Monad.State (gets)

import Data.Maybe (isJust)

import Xast.AST
import {-# SOURCE #-} Xast.Lowerer.Match (lowerMatchTo, patTy)
import Xast.Lowerer.Monad (Lowerer, freshKirName, freshKirLocalId)
import Xast.Lowerer.Mono (monoType, splitApp, mangleCtor, qualifiedCtor, ctorResultTy, requestIntrinsic, requestFunction, tupleCtor)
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
      shortCircuit <- shortCircuitOf callee
      case (shortCircuit, args) of
         (Just kind, [left, right]) -> lowerShortCircuit env info kind left right
         _ -> do
            lowered <- mapM (lowerExpr env) args
            let argInstrs = concatMap fst lowered
            let argValues = map snd lowered
            resultType <- monoType info.ty

            (instrs, value) <- case callee of
               ExpCon calleeInfo _ ident -> lowerConstruct resultType calleeInfo ident argValues
               ExpVar calleeInfo _ ident -> lowerCall resultType calleeInfo ident argValues
               _ -> todoAt__ info.location.pos "calling anything but a named function"
            return (argInstrs ++ instrs, value)

   ExpMatch info match -> do
      resultType <- monoType info.ty
      result <- freshKirLocalId
      instrs <- lowerMatchTo env resultType (DestLocal result) match
      return (instrs, KirLocalRef result)

   ExpLetIn _ letIn -> do
      (bindInstrs, env') <- lowerLetBindings env letIn.bindings
      (bodyInstrs, bodyVal) <- lowerExpr env' letIn.bindExpr
      return (bindInstrs ++ bodyInstrs, bodyVal)

   ExpVarGetter info tuple (GetTupleField index) -> lowerTupleElement env info tuple index
   ExpVarGetter info record (GetField field) -> lowerRecordField env info record field

   ExpIfThen info ite -> do
      condition  <- lowerExpr env ite.ifExpr
      whenTrue   <- lowerExpr env ite.thenExpr
      whenFalse  <- lowerExpr env ite.elseExpr
      resultType <- monoType info.ty
      lowerChoice ite.ifExpr.info.ty resultType condition whenTrue whenFalse

   unsupportedExpr ->
      todoAt__ (exprAnnotation unsupportedExpr).location.pos (unsupportedDescription unsupportedExpr)

-- | An operator of two @Bool@ values whose second operand is evaluated only when needed.
data ShortCircuit
   = ShortCircuitAnd  -- ^ @a && b@, the same as @if a then b else False@
   | ShortCircuitOr   -- ^ @a || b@, the same as @if a then True else b@

-- | Which short-circuit operator a called function is, if it is one.
shortCircuitOf :: Expr LivenessAnalyzed -> Lowerer (Maybe ShortCircuit)
shortCircuitOf callee = case callee of
   ExpVar info _ _ -> do
      intrinsic <- lookupIntrinsic info.res
      return $ case intrinsic of
         Just decl -> shortCircuitNamed decl.name.name
         Nothing   -> Nothing
   _ -> pure Nothing

shortCircuitNamed :: Ident -> Maybe ShortCircuit
shortCircuitNamed name = case name.inner of
   "opAnd" -> Just ShortCircuitAnd
   "opOr"  -> Just ShortCircuitOr
   _       -> Nothing

-- | @a && b@ and @a || b@: the right operand is lowered into one branch only.
lowerShortCircuit
   :: M.Map LocalId KirValue
   -> LivenessAnalyzed               -- ^ of the operator application
   -> ShortCircuit
   -> Expr LivenessAnalyzed          -- ^ the left operand
   -> Expr LivenessAnalyzed          -- ^ the right operand
   -> Lowerer ([KirInstruct], KirValue)
lowerShortCircuit env info kind left right = do
   condition  <- lowerExpr env left
   rightSide  <- lowerExpr env right
   resultType <- monoType info.ty
   let conditionType = (exprAnnotation left).ty
   let trueValue  = boolConstant conditionType (Ident "True")
   let falseValue = boolConstant conditionType (Ident "False")
   case kind of
      ShortCircuitAnd -> lowerChoice conditionType resultType condition rightSide falseValue
      ShortCircuitOr  -> lowerChoice conditionType resultType condition trueValue rightSide

lowerChoice
   :: Type                         -- ^ the type of the condition, @Bool@
   -> Type                         -- ^ the monomorphic type of the result
   -> ([KirInstruct], KirValue)    -- ^ the condition
   -> ([KirInstruct], KirValue)    -- ^ the branch for @True@
   -> ([KirInstruct], KirValue)    -- ^ the branch for @False@
   -> Lowerer ([KirInstruct], KirValue)
lowerChoice boolType resType (ifInstr, ifVal) (thenInstr, thenVal) (elseInstr, elseVal) = do
   let true  = boolTag boolType (Ident "True")
   let false = boolTag boolType (Ident "False")
   
   dst <- freshKirLocalId
   let match = KirMatch
         { ty         = resType
         , scrutinee  = ifVal
         , arms       =
            [ KirMatchArm
               { tag = true
               , branch = KirBranch
                  { instructs = thenInstr
                  , value = thenVal
                  }
               }
            , KirMatchArm
               { tag = false
               , branch = KirBranch
                  { instructs = elseInstr
                  , value = elseVal
                  }
               }
            ]
         , fallback   = Nothing
         , dest       = DestLocal dst
         , exhaustive = True
         }

   let instructions = ifInstr ++ [match]

   return (instructions, KirLocalRef dst)

-- | The tag of @True@ or @False@, from the type of the condition.
boolTag
   :: Type   -- ^ the type of the condition, @Bool@
   -> Ident  -- ^ @True@ or @False@
   -> KirTag
boolTag conditionType name = TagCtor (mangleCtor conditionType name)

-- | The value @True@ or @False@, which needs no instructions.
boolConstant :: Type -> Ident -> ([KirInstruct], KirValue)
boolConstant conditionType name = ([], KirConst (boolTag conditionType name))

lowerRecordField
   :: M.Map LocalId KirValue
   -> LivenessAnalyzed               -- ^ of the access
   -> Expr LivenessAnalyzed          -- ^ the record
   -> FieldName                      -- ^ the field name of the record
   -> Lowerer ([KirInstruct], KirValue)
lowerRecordField env info record field = do
   lowered <- lowerExpr env record
   readFieldOf info lowered (ctorOfType (exprAnnotation record).ty) field

-- | Reads one field of a value that is already lowered.
readFieldOf
   :: LivenessAnalyzed               -- ^ of the access
   -> ([KirInstruct], KirValue)      -- ^ the value whose field is read
   -> CtorName                       -- ^ the constructor the field belongs to
   -> FieldName
   -> Lowerer ([KirInstruct], KirValue)
readFieldOf info (baseInstructions, baseValue) ctorName fieldName = do
   fieldType <- monoType info.ty
   dst <- freshKirName
   let readInstruction = KirField
         { ty        = fieldType
         , src       = baseValue
         , ctor      = ctorName
         , fieldName = fieldName
         , dst       = dst
         }
   return (baseInstructions ++ [readInstruction], KirVar dst)

-- | The constructor of a type with one constructor, which is named like the type.
ctorOfType :: Type -> CtorName
ctorOfType valueType = case splitApp valueType of
   (TyCon typeName, _) -> mangleCtor valueType typeName.name
   _ -> unreachableWith ("a field of a type with no constructor: " ++ show valueType)

-- | An element of a tuple, e.g. @pair.0@.
lowerTupleElement
   :: M.Map LocalId KirValue
   -> LivenessAnalyzed               -- ^ of the access
   -> Expr LivenessAnalyzed          -- ^ the tuple
   -> Int                            -- ^ the index of the element
   -> Lowerer ([KirInstruct], KirValue)
lowerTupleElement env info tuple index = do
   (tupleInstructions, tupleValue) <- lowerExpr env tuple
   case (exprAnnotation tuple).ty of
      -- a tuple of one element is that element
      TyTuple [_] -> pure (tupleInstructions, tupleValue)
      TyTuple elementTypes -> do
         elementType <- monoType info.ty
         dst <- freshKirName
         let readElement = KirField
               { ty        = elementType
               , src       = tupleValue
               , ctor      = tupleCtor elementTypes
               , fieldName = tupleFieldName index
               , dst       = dst
               }
         return (tupleInstructions ++ [readElement], KirVar dst)
      -- a type with one positional constructor
      other -> readFieldOf info (tupleInstructions, tupleValue) (ctorOfType other) (tupleFieldName index)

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
   return ([construct], KirVar dst)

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
   return ([call], KirVar resultName)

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
   (bindInstrs, env') <- bindPatternTo env val pat
   (restInstrs, env'') <- lowerLetBindings env' rest

   let instructions = valInstrs ++ bindInstrs ++ restInstrs

   return (instructions, env'')

-- | Binds the names of an undoubted pattern to the parts of the value it takes apart.
bindPatternTo
   :: M.Map LocalId KirValue
   -> KirValue                    -- ^ the value the pattern takes apart
   -> Pattern LivenessAnalyzed
   -> Lowerer ([KirInstruct], M.Map LocalId KirValue)
bindPatternTo env val = \case
   PatVar info ident ->
      case info.res of
         Just (ResLocal localId) -> pure ([], M.insert localId val env)
         _ -> unreachableWith ("unresolved let binding " ++ show ident)

   PatWildcard _ -> pure ([], env)

   PatTuple _ [single] -> bindPatternTo env val single
   PatTuple _ subPatterns -> bindTuple env val subPatterns
   PatCon info ident subPatterns -> bindConstructor env val info ident subPatterns

   other -> unreachableWith $ "a doubtful pattern in a let: " ++ show other

-- | A tuple pattern takes apart the fields of the tuple
bindTuple
   :: M.Map LocalId KirValue
   -> KirValue                       -- ^ the tuple
   -> [Pattern LivenessAnalyzed]     -- ^ one pattern per element
   -> Lowerer ([KirInstruct], M.Map LocalId KirValue)
bindTuple env val subPatterns =
   let elementTypes = map patTy subPatterns
       ctorName = tupleCtor elementTypes
       fieldNames = tupleFieldNames (length subPatterns)
   in bindFields env val ctorName fieldNames subPatterns

-- | A constructor pattern takes apart the fields of its constructor.
bindConstructor
   :: M.Map LocalId KirValue
   -> KirValue                       -- ^ the value of the constructor
   -> LivenessAnalyzed               -- ^ of the pattern
   -> CtorName
   -> [Pattern LivenessAnalyzed]     -- ^ one pattern per field
   -> Lowerer ([KirInstruct], M.Map LocalId KirValue)
bindConstructor env val info ctorName subPatterns = do
   fieldNamesOfCtor <- gets (.ctorFieldNames)
   let declaredName = qualifiedCtor info.ty ctorName
   let fieldNames = M.findWithDefault [] declaredName fieldNamesOfCtor
   let mangledName = mangleCtor info.ty ctorName
   bindFields env val mangledName fieldNames subPatterns

-- | Gives every field of a value to the pattern for it.
bindFields
   :: M.Map LocalId KirValue
   -> KirValue                       -- ^ the value whose fields are taken
   -> CtorName                       -- ^ the constructor the fields belong to
   -> [FieldName]                    -- ^ their names, in order
   -> [Pattern LivenessAnalyzed]     -- ^ one pattern per field
   -> Lowerer ([KirInstruct], M.Map LocalId KirValue)
bindFields env val ctorName fieldNames subPatterns =
   foldM (bindField val ctorName) ([], env) (zip fieldNames subPatterns)

-- | One field: read it, then take it apart by its own pattern.
--   A wildcard reads nothing.
bindField
   :: KirValue                                      -- ^ the value whose field is taken
   -> CtorName
   -> ([KirInstruct], M.Map LocalId KirValue)       -- ^ what is bound so far
   -> (FieldName, Pattern LivenessAnalyzed)
   -> Lowerer ([KirInstruct], M.Map LocalId KirValue)
bindField _ _ bound (_, PatWildcard _) = pure bound
bindField val ctorName (instructions, env) (fieldName, subPattern) = do
   fieldType <- monoType (patTy subPattern)
   dst <- freshKirName
   let readField = KirField
         { ty        = fieldType
         , src       = val
         , ctor      = ctorName
         , fieldName = fieldName
         , dst       = dst
         }

   (innerInstructions, env') <- bindPatternTo env (KirVar dst) subPattern
   return (instructions ++ [readField] ++ innerInstructions, env')
