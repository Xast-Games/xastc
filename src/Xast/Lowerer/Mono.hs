{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
module Xast.Lowerer.Mono where

import qualified Data.Map as M
import qualified Data.Text as T

import Control.Monad (forM, forM_, unless)
import Control.Monad.State (gets, modify)
import Control.Monad.Writer (tell)

import Data.Text (Text)

import Text.Read (readMaybe)

import Xast.AST
import Xast.Lowerer.Monad (Lowerer)
import Xast.Lowerer.Types
import Xast.Utils.Generic (unreachableWith, (|>))

splitApp :: Type -> (Type, [Type])
splitApp = go []
   where
      go accumulator (TyApp func arg) = go (arg : accumulator) func
      go accumulator other            = (other, accumulator)

subst :: M.Map Ident Type -> Type -> Type
subst substitution = \case
   TyGnr name         -> M.findWithDefault (TyGnr name) name substitution
   TyApp func arg     -> TyApp (subst substitution func) (subst substitution arg)
   TyTuple elements   -> TyTuple (map (subst substitution) elements)
   TyFn params res    -> functionType (map (mapMarked (subst substitution)) params) (map (mapMarked (subst substitution)) res)
   other              -> other

monoType :: Type -> Lowerer Type
monoType type' = case splitApp type' of
   (TyCon qualified, args) -> do
      isUser <- gets (M.member qualified . (.typeTmpls))
      if not isUser then 
         pure type'
      else do
         mapM_ monoType args
         kirName <- requestType (TypeInst qualified args)
         return (monomorphicType kirName)

   _ -> case type' of
      TyTuple [single] -> monoType single
      TyTuple elementTypes@(_ : _) -> do
         mapM_ monoType elementTypes
         let tupleInst = TypeInst (tupleName (length elementTypes)) elementTypes
         tupleKirName <- requestType tupleInst
         return (monomorphicType tupleKirName)

      TyFn params results -> functionType <$> mapM monoMarked params <*> mapM monoMarked results
      _                   -> pure type'

-- | A parameter or result with its type made monomorphic; the mark is kept.
monoMarked :: MarkedType -> Lowerer MarkedType
monoMarked marked = MarkedType marked.mark <$> monoType marked.ty

-- | The type of a monomorphized instance. Its name is already the final flat name,
--   module prefix included, so it is not qualified again.
monomorphicType :: KirName -> Type
monomorphicType kirName = TyCon QualifiedIdent { moduleName = Nothing, name = Ident kirName.text }

requestType :: TypeInst -> Lowerer KirName
requestType instance' = gets (M.lookup instance' . (.typeInsts)) >>= \case
   Just existingName -> pure existingName
   Nothing -> do
      let kirName = KirName (mangle instance')
      modify $ \state -> state
         { typeInsts = M.insert instance' kirName state.typeInsts
         , typeQueue = instance' : state.typeQueue
         }
      return kirName

-- | The name of a function at the types of one use. A generic function gets
--   an instance per set of types, e.g. @Std_Option_isSome_Std_Num_Int@.
requestFunction
   :: QualifiedIdent
   -> Type  -- ^ type at this use, e.g. @fn(Option Int) -> Bool@
   -> Lowerer KirName
requestFunction name usedType = do
   template <- lookupFunctionTemplate name
   let typeParams = bindTypeParams (signatureType template.signature) usedType
   typeArgs <- mapM monoType (M.elems typeParams)
   let instance' = TypeInst { name = name, args = typeArgs }

   known <- gets (M.member instance' . (.funcInsts))
   unless (M.null typeParams || known) $
      enqueueFunction FunctionRequest { instance' = instance', typeParams = typeParams }
   return (KirName (mangle instance'))

lookupFunctionTemplate :: QualifiedIdent -> Lowerer FunctionTemplate
lookupFunctionTemplate name = gets (M.lookup name . (.funcTmpls)) >>= \case
   Just found -> pure found
   Nothing    -> error ("no template for function " ++ show name)

-- | E.g. @fn(Option a) -> Bool@ for @fn isSome (Option a) -> Bool;@
signatureType :: FuncDef -> Type
signatureType funcDef = functionType (map (.node) funcDef.args) (map (.node) funcDef.results)

enqueueFunction :: FunctionRequest -> Lowerer ()
enqueueFunction request = modify $ \state -> state
   { funcInsts = M.insert request.instance' (KirName (mangle request.instance')) state.funcInsts
   , funcQueue = state.funcQueue ++ [request]
   }

-- | Replaces each generic and @number@ by its type at one use,
--   e.g. @Option a@ becomes @Option Int@ with @{ a ↦ Int }@.
substituteTypeParams :: M.Map Type Type -> Type -> Type
substituteTypeParams typeParams type' = case M.lookup type' typeParams of
   Just bound -> bound
   Nothing    -> case type' of
      TyApp func arg   -> TyApp (substituteTypeParams typeParams func) (substituteTypeParams typeParams arg)
      TyTuple elements -> TyTuple (map (substituteTypeParams typeParams) elements)
      TyFn params results -> functionType (map (mapMarked (substituteTypeParams typeParams)) params) (map (mapMarked (substituteTypeParams typeParams)) results)
      other            -> other

-- | Requests an intrinsic instance for the types of one use.
--   Named like type instances, e.g. @Std_Ops_opAdd_Std_Num_Int@.
requestIntrinsic
   :: IntrinsicDecl
   -> Type  -- ^ type at this use, e.g. @fn(Int, Int) -> Int@
   -> Lowerer KirName
requestIntrinsic decl usedType = do
   let declaredType = functionType (map readOnly decl.args) [readOnly decl.retType]
   let typeParams = bindTypeParams declaredType usedType
   typeArgs <- mapM monoType (M.elems typeParams)
   let instance' = TypeInst { name = decl.name, args = typeArgs }

   gets (M.lookup instance' . (.intrinsicInsts)) >>= \case
      Just existing -> pure existing.name
      Nothing -> do
         (params, result) <- monoSignature usedType
         let definition = KirIntrinsicDef
               { name      = KirName (mangle instance')
               , intrinsic = decl.name.name
               , params    = params
               , retTy     = result
               }
         modify $ \state -> state { intrinsicInsts = M.insert instance' definition state.intrinsicInsts }
         return definition.name

-- | The monomorphic parameter and result types of a function type,
--   e.g. @([Int, Int], Bool)@ for @fn(Int, Int) -> Bool@.
monoSignature :: Type -> Lowerer ([Type], Type)
monoSignature = \case
   TyFn params results -> do
      monoParams <- mapM (monoType . (.ty)) params
      monoResult <- monoType (joinResults results)
      return (monoParams, monoResult)
   other -> error ("function used at a non-function type " ++ show other)

-- | Maps each generic, @number@ and @concatenative@ of a signature to its type
--   at one use. Keyed by the declared type, so the order is stable.
bindTypeParams
   :: Type  -- ^ as declared, e.g. @fn(number, number) -> Bool@
   -> Type  -- ^ as used, e.g. @fn(Int, Int) -> Bool@
   -> M.Map Type Type
bindTypeParams declared used = case (declared, used) of
   (TyGnr _, _)                 -> M.singleton declared used
   (TyInt _, _)                 -> M.singleton declared used
   (TyApp declaredFunc declaredArg, TyApp usedFunc usedArg) ->
      bindTypeParams declaredFunc usedFunc <> bindTypeParams declaredArg usedArg
   (TyTuple declaredElements, TyTuple usedElements) ->
      M.unions (zipWith bindTypeParams declaredElements usedElements)
   (TyFn declaredParams declaredResults, TyFn usedParams usedResults) ->
      let declaredTypes = map (.ty) declaredParams ++ [joinResults declaredResults]
          usedTypes = map (.ty) usedParams ++ [joinResults usedResults]
      in M.unions (zipWith bindTypeParams declaredTypes usedTypes)
   _                            -> M.empty

-- | Requests every @Tag type up front. Other types are instantiated only when
--   a function or system uses them, but a tag is an ECS component that must
--   exist even if no code mentions it.
requestTagTypes :: Lowerer ()
requestTagTypes = do
   templates <- gets (M.toList . (.typeTmpls))
   let tagTypeNames = templates
         |> filter (\(_, template) -> isTagTemplate template)
         |> map fst
   forM_ tagTypeNames $ \typeName ->
      requestType TypeInst { name = typeName, args = [] }

-- | A non-generic type marked @Tag (generic tags are rejected by the semantic analyzer).
isTagTemplate :: TypeDef -> Bool
isTagTemplate template =
   let tag = ModTag `elem` template.modifiers
   in tag && null template.generics

drainTypes :: Lowerer ()
drainTypes = gets (.typeQueue) >>= \case
   []                 -> pure ()
   (instance' : rest) -> do
      modify $ \state -> state { typeQueue = rest }
      typeDef <- buildTypeDef instance'
      tell [typeDef]
      drainTypes

buildTypeDef :: TypeInst -> Lowerer KirTypeDef
buildTypeDef instance' = case tupleArity instance'.name of
   Just arity -> buildTupleDef arity instance'
   Nothing    -> buildUserTypeDef instance'

buildTupleDef :: Int -> TypeInst -> Lowerer KirTypeDef
buildTupleDef arity instance' = do
   unless (length instance'.args == arity) $
      error ("wrong number of elements for tuple type " ++ show instance'.name)

   fieldTypes <- mapM monoType instance'.args
   let fieldNames = tupleFieldNames arity
   let fields = zipWith (\name fieldType -> KirFieldDef { name = name, ty = fieldType }) fieldNames fieldTypes
   let mangledName = mangle instance'
   let ctor = KirCtor { name = tupleCtor instance'.args, fields = fields }

   return KirTypeDef
      { name  = KirName mangledName
      , ctors = [ctor]
      , mods = []
      }

-- | Tuples are not declared in any module, so their name has none.
tupleName :: Int -> QualifiedIdent
tupleName arity = QualifiedIdent { moduleName = Nothing, name = Ident ("tup" <> tshow arity) }

-- | The constructor of a tuple type: named like the type instance itself.
tupleCtor
   :: [Type]  -- ^ the types of the tuple elements, e.g. @[Int, Bool]@
   -> CtorName
tupleCtor elementTypes =
   let tupleInstance = TypeInst { name = tupleName (length elementTypes), args = elementTypes }
       mangledText = mangle tupleInstance
   in Ident mangledText

tupleArity :: QualifiedIdent -> Maybe Int
tupleArity qualified = case qualified.moduleName of
   Just _  -> Nothing
   Nothing -> do
      digits <- T.stripPrefix "tup" qualified.name.inner
      readMaybe (T.unpack digits)

buildUserTypeDef :: TypeInst -> Lowerer KirTypeDef
buildUserTypeDef instance' = do
   template <- gets (M.lookup instance'.name . (.typeTmpls)) >>= \case
      Just found -> pure found
      Nothing    -> error ("no template for type " ++ show instance'.name)

   unless (length template.generics == length instance'.args) $
      error ("wrong number of type arguments for type " ++ show instance'.name)

   let substitution = M.fromList (zip template.generics instance'.args)
   ctors <- forM template.ctors $ \ctor -> do
      fields <- forM (payloadFields ctor.payload) $ \(fieldName, fieldType) -> do
         monoFieldType <- monoType (subst substitution fieldType)
         return KirFieldDef { name = fieldName, ty = monoFieldType }
      return KirCtor
         { name   = mangleCtor (foldl TyApp (TyCon instance'.name) instance'.args) ctor.name
         , fields = fields
         }
   
   return KirTypeDef 
      { name = KirName (mangle instance')
      , ctors = ctors 
      , mods = template.modifiers
      }

-- | The fields of a type with one constructor, with monomorphic types.
instanceFields
   :: Type  -- ^ the type as annotated, e.g. @Box Int@, not its monomorphic name
   -> Lowerer [(FieldName, Type)]
instanceFields valueType = case splitApp valueType of
   (TyCon typeName, typeArgs) -> do
      template <- gets (M.lookup typeName . (.typeTmpls)) >>= \case
         Just found -> pure found
         Nothing    -> unreachableWith ("no template for type " ++ show typeName)

      ctor <- case template.ctors of
         [single] -> pure single
         _        -> unreachableWith ("fields of a type without exactly one constructor: " ++ show typeName)

      let substitution = M.fromList (zip template.generics typeArgs)
      forM (payloadFields ctor.payload) $ \(fieldName, fieldType) -> do
         monoFieldType <- monoType (subst substitution fieldType)
         return (fieldName, monoFieldType)

   _ -> unreachableWith ("fields of a type with no constructor: " ++ show valueType)

-- | Name of a constructor once its type has been instantiated: the name of that
--   type instance followed by the constructor's own name (@A Int@, @B@ -> @Main_A_Int_B@),
--   so it never clashes with its type or with constructors of other instances.
mangleCtor
   :: Type      -- ^ the constructor's result type, e.g. @A Int@
   -> CtorName  -- ^ the constructor's own name, e.g. @B@
   -> CtorName
mangleCtor resultType ctorName = case splitApp resultType of
   (TyCon typeName, typeArgs) ->
      let typeInstance = TypeInst { name = typeName, args = typeArgs }
          mangledText = mangle typeInstance <> "_" <> ctorName.inner
      in Ident mangledText
   _ -> ctorName

-- | A constructor qualified with the module of its type, which also declares it.
qualifiedCtor
   :: Type      -- ^ the constructor's result type, e.g. @A Int@
   -> CtorName
   -> QualifiedIdent
qualifiedCtor resultType ctorName = case splitApp resultType of
   (TyCon typeName, _) -> QualifiedIdent { moduleName = typeName.moduleName, name = ctorName }
   _                   -> QualifiedIdent { moduleName = Nothing, name = ctorName }

ctorResultTy :: Type -> Type
ctorResultTy = \case
   TyFn _ results -> joinResults results
   other          -> other

mangle :: TypeInst -> Text
mangle instance' = T.intercalate "_" (flatName instance'.name : map mangleArg instance'.args)

-- | A declared name flattened into one identifier: 
--   prefixed with its module, if it has one.
flatName :: QualifiedIdent -> Text
flatName qualified = case qualified.moduleName of
   Just module' -> namespacedName module' qualified.name
   Nothing      -> qualified.name.inner

mangleArg :: Type -> Text
mangleArg type' = case splitApp type' of
   (TyCon qualified, [])   -> flatName qualified
   (TyCon qualified, args) -> wrap (mangle (TypeInst qualified args))
   _                       -> case type' of
      TyTuple elements   -> wrap (mangle (TypeInst (tupleName (length elements)) elements))
      TyFn params results ->
         let token = "fn" <> tshow (length params) <> marksToken params results
         in wrap (joinToken token (map (.ty) params ++ [joinResults results]))
      _                  -> error ("mangling: unexpected type " ++ show type')

-- | The @*@ of a function type in a mangled name, e.g. @t1h0@ for
--   @fn(Int, *Vec a) -> *Vec a@: instances that differ only in marks get different names.
marksToken :: [MarkedType] -> [MarkedType] -> Text
marksToken params results =
   let takenAt marked = [ index | (index, MarkedType Take _) <- zip [0 :: Int ..] marked ]
   in T.concat (map (("t" <>) . tshow) (takenAt params) ++ map (("h" <>) . tshow) (takenAt results))

wrap :: Text -> Text
wrap text = "_" <> text <> "_"

joinToken :: Text -> [Type] -> Text
joinToken prefix types = T.intercalate "_" (prefix : map mangleArg types)

tshow :: Int -> Text
tshow = T.pack . show
