{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
module Xast.AST where

import qualified Data.Set as S

import Data.List (intercalate)
import Data.Text (Text, unpack, pack)

import GHC.Generics (Generic)

import Text.Megaparsec (SourcePos)

import Xast.Utils.Generic ((|>))

data Located a = Located
   { location :: Location
   , node     :: a
   }
   deriving (Show, Ord, Functor, Foldable, Traversable)

instance Eq a => Eq (Located a) where
   (==) :: Eq a => Located a -> Located a -> Bool
   a == b = a.node == b.node

data Location = Location
   { pos    :: SourcePos
   , offset :: Int
   , length :: Int
   }
   deriving (Eq, Show, Ord)

sortLocByPos :: Location -> Location -> Ordering
sortLocByPos a b = compare a.pos b.pos

-- | A modifier's name, without its arguments, e.g. @\@Pipeline@ for @\@Pipeline(Physics)@.
displayModifier :: Modifier -> String
displayModifier = \case
   ModSharedVariant _      -> "@SharedVariant"
   ModMemoize              -> "@Memoize"
   ModInline               -> "@Inline"
   ModDeprecated _         -> "@Deprecated"
   ModCompileTime          -> "@CompileTime"
   ModCompDispatchMode _   -> "@Mode"
   ModPipeline _           -> "@Pipeline"
   ModParallel             -> "@Parallel"
   ModResource             -> "@Resource"
   ModPermanent            -> "@Permanent"
   ModCopyable _           -> "@Copyable"
   ModPod                  -> "@Pod"
   ModDrop _               -> "@Drop"
   ModTag                  -> "@Tag"
   ModNonExhaustive        -> "@NonExhaustive"
   ModIntrinsic            -> "@Intrinsic"

-- | An annotation written before a declaration, e.g. @\@Inline@.
data Modifier
   = ModSharedVariant Ident
   | ModMemoize
   | ModInline
   | ModDeprecated Text
   | ModCompileTime
   | ModCompDispatchMode ComponentDispatchMode
   | ModPipeline Ident
   | ModParallel
   | ModResource
   | ModPermanent                      -- ^ a zero-sized resource that always exists and is never removed
   | ModCopyable (Maybe FunctionName)  -- ^ with the function that copies it, e.g. @\@Copyable(cloneVec)@
   | ModPod                            -- ^ copied bit by bit
   | ModDrop FunctionName              -- ^ the function called at the last use, e.g. @\@Drop(dropVec)@
   | ModTag
   | ModNonExhaustive
   | ModIntrinsic
   deriving (Eq, Show)

-- | A kind of declaration that modifiers can be written on.
data ModifierTarget
   = OnFunction
   | OnExternFunction
   | OnSystem
   | OnType
   | OnExternType
   deriving (Eq, Show)

-- | Where a modifier may be written, e.g. @\@Inline@ on functions and extern functions.
modifierTargets :: Modifier -> [ModifierTarget]
modifierTargets = \case
   ModSharedVariant _      -> [OnFunction]
   ModMemoize              -> [OnFunction]
   ModInline               -> [OnFunction, OnExternFunction]
   ModDeprecated _         -> [OnFunction]
   ModCompileTime          -> [OnFunction, OnExternFunction]
   ModCompDispatchMode _   -> [OnSystem]
   ModPipeline _           -> [OnSystem]
   ModParallel             -> [OnSystem]
   ModResource             -> [OnType, OnExternType]
   ModPermanent            -> [OnType]
   ModCopyable _           -> [OnType, OnExternType]
   ModPod                  -> [OnType, OnExternType]
   ModDrop _               -> [OnType, OnExternType]
   ModTag                  -> [OnType]
   ModNonExhaustive        -> [OnType]
   ModIntrinsic            -> [OnExternFunction]

displayTarget :: ModifierTarget -> String
displayTarget = \case
   OnFunction       -> "a function"
   OnExternFunction -> "an extern function"
   OnSystem         -> "a system"
   OnType           -> "a type"
   OnExternType     -> "an extern type"

data ComponentDispatchMode
   = CDMStrict
   | CDMSafe
   | CDMDynamic
   deriving (Eq, Show)

data Program a = Program
   { moduleDef :: ModuleDef
   , imports   :: [Located ImportDef]
   , stmts     :: [Stmt a]
   , src       :: Text
   }
   deriving (Eq, Show, Functor, Foldable, Traversable)

type ModBind = Maybe Ident

-- | Name of a local or global variable or function.
type VarName = Ident
-- | Name of a type.
type TypeName = Ident
-- | Name of a data constructor.
type CtorName = Ident
-- | Name of a record field.
type FieldName = Ident
-- | Name of a generic type parameter.
type GenericName = Ident
-- | Name of a function.
type FunctionName = Ident
-- | Name of a system.
type SystemName = Ident

newtype Parsed = ParsedInfo
   { location :: Location
   }
   deriving Show

instance Eq Parsed where
   (==) :: Parsed -> Parsed -> Bool
   _ == _ = True

data Resolved = ResolvedInfo
   { location :: Location
   , res      :: Maybe Resolution
   }
   deriving Show

instance Eq Resolved where
   (==) :: Resolved -> Resolved -> Bool
   a == b = a.res == b.res

data Typed = TypedInfo
   { location :: Location
   , ty       :: Type
   , res      :: Maybe Resolution
   }
   deriving Show

instance Eq Typed where
   (==) :: Typed -> Typed -> Bool
   a == b = a.ty == b.ty && a.res == b.res

data Desugared = DesugaredInfo
   { location :: Location
   , ty  :: Type
   , res :: Maybe Resolution
   }
   deriving Show

instance Eq Desugared where
   (==) :: Desugared -> Desugared -> Bool
   a == b = a.ty == b.ty && a.res == b.res

data LivenessAnalyzed = LivenessInfo
   { location :: Location
   , ty       :: Type
   , res      :: Maybe Resolution
   , decision :: Maybe OwnershipDecision
   }
   deriving Show

instance Eq LivenessAnalyzed where
   (==) :: LivenessAnalyzed -> LivenessAnalyzed -> Bool
   a == b = a.ty == b.ty && a.res == b.res

desugaredInfo :: Typed -> Desugared
desugaredInfo ti = DesugaredInfo ti.location ti.ty ti.res

livenessInfo :: Maybe OwnershipDecision -> Desugared -> LivenessAnalyzed
livenessInfo decision di = LivenessInfo di.location di.ty di.res decision

newtype LocalId = LocalId { inner :: Int }
   deriving (Eq, Ord, Show)
newtype FunctionId = FunctionId { inner :: Int }
   deriving (Eq, Ord, Show)
newtype ConstructorId = ConstructorId { inner :: Int }
   deriving (Eq, Ord, Show)
newtype ExternId = ExternId { inner :: Int }
   deriving (Eq, Ord, Show)

data Resolution
   = ResLocal LocalId
   | ResFunction FunctionId
   | ResConstructor ConstructorId
   | ResExternFunction ExternId
   deriving (Eq, Show)

data Expr a
   = ExpVar { info :: a, bind :: ModBind, name :: VarName }          -- add, a
   | ExpCon { info :: a, bind :: ModBind, ctor :: CtorName }         -- Nothing, Just
   | ExpTuple { info :: a, elements :: [Expr a] }                    -- (pos, Event (p, pos));
   | ExpList { info :: a, elements :: [Expr a] }                     -- [a, 12, b, c]
   | ExpLit { info :: a, literal :: Literal }                        -- "abc", 12
   | ExpLambda { info :: a, lambda :: Lambda a }                     -- .\x y -> x + y
   | ExpApp { info :: a, head :: Expr a, operand :: Expr a }         -- Just 12, func a b
   | ExpLetIn { info :: a, letIn :: LetIn a }                        -- let a = 1 and let b = 2 in ...
   | ExpMatch { info :: a, match :: Match a }                        -- match EXPR of
   | ExpIfThen { info :: a, ifThenElse :: IfThenElse a }             -- if ... then ... else ...
   | ExpRecConstruct { info :: a, construct :: RecConstruct a }      -- Point { x = 12, y = 34 }
   | ExpRecUpdate { info :: a, update :: RecUpdate a }               -- value { field = 12, field2 = True }
   | ExpVarGetter { info :: a, base :: Expr a, getter :: Getter }    -- var.x, tuple.0
   deriving (Eq, Show, Functor, Foldable, Traversable)

-- | The head of an application and its arguments: @f a b@ is @(f, [a, b])@.
applicationSpine :: Expr a -> (Expr a, [Expr a])
applicationSpine expr = go expr []
   where 
      go :: Expr a -> [Expr a] -> (Expr a, [Expr a])
      go e accumulator = case e of
         ExpApp _ head' operand -> 
            go head' (operand : accumulator)
         head' -> 
            (head', accumulator)

applicationSpineInfos :: Expr a -> (Expr a, [(a, Expr a)])
applicationSpineInfos expr = go expr []
   where
      go :: Expr a -> [(a, Expr a)] -> (Expr a, [(a, Expr a)])
      go e accumulator = case e of
         ExpApp { info, head = head', operand } -> 
            go head' ((info, operand) : accumulator)
         head' -> 
            (head', accumulator)

-- | The expressions directly inside an expression.
subexpressions :: Expr a -> [Expr a]
subexpressions = \case
   ExpVar {}                         -> []
   ExpCon {}                         -> []
   ExpLit {}                         -> []
   ExpTuple { elements }             -> elements
   ExpList { elements }              -> elements
   ExpLambda { lambda }              -> [lambda.body]
   ExpApp { head = callee, operand } -> [callee, operand]
   ExpLetIn { letIn }                -> map (.value) letIn.bindings ++ [letIn.bindExpr]
   ExpMatch { match }                -> match.baseExpr : map (.body) match.matches
   ExpIfThen { ifThenElse }          -> [ifThenElse.ifExpr, ifThenElse.thenExpr, ifThenElse.elseExpr]
   ExpRecConstruct { construct }     -> map (.value) construct.assigns
   ExpRecUpdate { update }           -> update.base : map (.value) update.assigns
   ExpVarGetter { base }             -> [base]

data Getter
   = GetField FieldName
   | GetTupleField Int
   deriving (Eq, Ord, Show)

data RecConstruct a = RecConstruct
   { bind      :: ModBind
   , con       :: CtorName
   , assigns   :: [RecAssign a]
   }
   deriving (Eq, Show, Functor, Foldable, Traversable)

data RecUpdate a = RecUpdate
   { base      :: Expr a
   , assigns   :: [RecAssign a]
   }
   deriving (Eq, Show, Functor, Foldable, Traversable)

data RecAssign a = RecAssign
   { name  :: Located FieldName
   , value :: Expr a
   }
   deriving (Eq, Show, Functor, Foldable, Traversable)

data BuiltinOp 
   -- Math
   = OpPlus    -- +
   | OpNeg     -- -
   | OpMinus   -- -
   | OpMul     -- *
   | OpDiv     -- /
   | OpMod     -- %
   | OpPow     -- **
   -- Logical
   | OpEq      -- ==
   | OpNeq     -- !=
   | OpLt      -- <
   | OpGt      -- >
   | OpLe      -- <=
   | OpGe      -- >=
   | OpAnd     -- &&
   | OpOr      -- ||
   | OpNot     -- !
   | OpPipe    -- |>
   | OpApply   -- <|
   | OpConcat  -- <>
   -- Bitwise
   | OpBitAnd  -- &
   | OpBitOr   -- |
   | OpBitXor  -- ^
   | OpShl     -- <<
   | OpShr     -- >>
   deriving (Eq, Show)

data Match a = Match
   { baseExpr   :: Expr a
   , matches    :: [MatchWing a]
   , exhaustive :: Bool
   }
   deriving (Eq, Show, Functor, Foldable, Traversable)

data MatchWing a = MatchWing
   { pat  :: Pattern a
   , body :: Expr a
   }
   deriving (Eq, Show, Functor, Foldable, Traversable)

data IfThenElse a = IfThenElse
   { ifExpr    :: Expr a
   , thenExpr  :: Expr a
   , elseExpr  :: Expr a
   }
   deriving (Eq, Show, Functor, Foldable, Traversable)

data Lambda a = Lambda
   { args :: [LambdaParam a]
   , body :: Expr a
   }
   deriving (Eq, Show, Functor, Foldable, Traversable)

data LambdaParam a = LambdaParam
   { mark :: Mark
   , pat  :: Pattern a
   }
   deriving (Eq, Show, Functor, Foldable, Traversable)

data LetIn a = LetIn
   { bindings  :: [Let a]
   , bindExpr  :: Expr a
   }
   deriving (Eq, Show, Functor, Foldable, Traversable)

data Let a = Let
   { pat    :: Pattern a
   , value  :: Expr a
   }
   deriving (Eq, Show, Functor, Foldable, Traversable)

data Literal
   = LitInt IntLiteral
   | LitFloat Float
   | LitDouble Double
   | LitString Text
   | LitChar Char
   deriving (Eq, Show)

data IntLiteral = IntLiteral
   { kind :: IntKind
   , value :: Integer
   }
   deriving (Eq, Show)

data IntKind
   = Size
   | Long
   | Int
   | Short
   | Byte
   | USize
   | ULong
   | UInt
   | UShort
   | UByte
   deriving (Eq, Show)

data Extern = ExtFunc ExternFunc | ExtType ExternType
   deriving (Eq, Show)

data ExternFunc = ExternFunc
   { location  :: Location
   , modifiers :: [Modifier]
   , name      :: FunctionName
   , args      :: [Located MarkedType]
   , results   :: [Located MarkedType]  -- ^ one slot, or the slots of a tuple with a @*@: @(Int, *Console)@
   }
   deriving (Eq, Show)

data ExternType = ExternType
   { location  :: Location
   , modifiers :: [Modifier]
   , name      :: TypeName
   , generics  :: [GenericName]
   }
   deriving (Eq, Show)

data Func a = FnDef FuncDef | FnImpl (FuncImpl a)
   deriving (Eq, Show, Functor, Foldable, Traversable)

-- fn myFunc (Type1, Type2) -> TypeReturn
data FuncDef = FuncDef
   { location  :: Location
   , modifiers :: [Modifier]
   , name      :: FunctionName
   , args      :: [Located MarkedType]
   , results   :: [Located MarkedType]  -- ^ one slot, or the slots of a tuple with a @*@: @(Int, *Console)@
   }
   deriving (Eq, Show)

-- fn IDENT arg1 arg2 ... argN = <IMPL>
data FuncImpl a = FuncImpl
   { location :: Location
   , name     :: FunctionName
   , args     :: [Pattern a]
   , body     :: Expr a
   }
   deriving (Eq, Show, Functor, Foldable, Traversable)

data Pattern a
   = PatVar { info :: a, name :: VarName }                              -- a
   | PatWildcard a                                                      -- _
   | PatLit { info :: a, literal :: Literal }                           -- "abc"
   | PatList { info :: a, elements :: [Pattern a] }                     -- [a, 2, 3]
   | PatTuple { info :: a, elements :: [Pattern a] }                    -- (a, _, 12)
   | PatCon { info :: a, ctor :: CtorName, args :: [Pattern a] }        -- Either a b
   deriving (Eq, Show, Functor, Foldable, Traversable)

patAnnotation :: Pattern a -> a
patAnnotation = \case
   PatVar a _ -> a
   PatWildcard a -> a
   PatLit a _ -> a
   PatList a _ -> a
   PatTuple a _ -> a
   PatCon a _ _ -> a

patType :: Pattern Typed -> Type
patType = (.ty) . patAnnotation

exprAnnotation :: Expr a -> a
exprAnnotation = \case
   ExpVar a _ _         -> a
   ExpCon a _ _         -> a
   ExpTuple a _         -> a
   ExpList a _          -> a
   ExpLit a _           -> a
   ExpLambda a _        -> a
   ExpApp a _ _         -> a
   ExpLetIn a _         -> a
   ExpMatch a _         -> a
   ExpIfThen a _        -> a
   ExpRecConstruct a _  -> a
   ExpRecUpdate a _     -> a
   ExpVarGetter a _ _   -> a

-- | The expression with its own annotation replaced, the inner ones kept.
withExprAnnotation :: a -> Expr a -> Expr a
withExprAnnotation new = \case
   ExpVar _ bind name          -> ExpVar new bind name
   ExpCon _ bind ctor          -> ExpCon new bind ctor
   ExpTuple _ elements         -> ExpTuple new elements
   ExpList _ elements          -> ExpList new elements
   ExpLit _ literal            -> ExpLit new literal
   ExpLambda _ lambda          -> ExpLambda new lambda
   ExpApp _ callee operand     -> ExpApp new callee operand
   ExpLetIn _ letIn            -> ExpLetIn new letIn
   ExpMatch _ match            -> ExpMatch new match
   ExpIfThen _ ifThenElse      -> ExpIfThen new ifThenElse
   ExpRecConstruct _ construct -> ExpRecConstruct new construct
   ExpRecUpdate _ update       -> ExpRecUpdate new update
   ExpVarGetter _ base getter  -> ExpVarGetter new base getter

exprLoc :: Expr Parsed -> Location
exprLoc = (.location) . exprAnnotation

patLoc :: Pattern Parsed -> Location
patLoc = (.location) . patAnnotation

newtype Module = Module { idents :: [Ident] }
   deriving (Eq, Ord)

moduleToPath :: Module -> String -> String
moduleToPath (Module ids) extension = "src/" ++ concatMap (\(Ident t) -> unpack t ++ "/") (init ids) ++ unpack (let Ident t = last ids in t) ++ extension

namespacedName :: Module -> Ident -> Text
namespacedName (Module ids) name = pack $ concatMap (\(Ident t) -> unpack t ++ "_") ids ++ unpack name.inner

instance Show Module where
   show :: Module -> String
   show (Module []) = undefined
   show (Module [x]) = show x
   show (Module (x:xs)) = show x ++ "." ++ show (Module xs)

data ModuleDef = ModuleDef
   { location :: Location
   , name     :: Module
   , export   :: Located ExportPayload
   }
   deriving (Eq, Show)

data ExportPayload
   = ExpFull
   | ExpSelect [ExportItem]
   deriving (Eq, Show)

-- | One entry of an export list, e.g. @Option(..)@ or @Player(name, hp)@.
data ExportItem = ExportItem
   { name    :: Ident
   , members :: ExportMembers
   }
   deriving (Eq, Show)

data ExportMembers
   = NoMembers            -- ^ @Vec@: a function, or a type without its constructors and fields
   | AllMembers           -- ^ @Option(..)@: every constructor and field
   | SomeMembers [Ident]  -- ^ @Player(Player, name)@: these constructors and fields
   deriving (Eq, Show)

data ImportDef = ImportDef
   { importModule :: Module
   , payload      :: ImportPayload
   }
   deriving (Eq, Show, Ord)

data ImportPayload
   = ImpAlias (Located Ident)
   | ImpSelect [Located Ident]
   | ImpFull
   deriving (Eq, Show, Ord)

data ImportIntersection
   = InterModule (Located Module)
   | InterSelect { moduleName :: Module, idents :: [Located Ident] }
   deriving (Eq, Show, Ord)

intersectIdents :: [Located Ident] -> [Located Ident] -> [Located Ident]
intersectIdents as bs = [b | b@(Located _ bi) <- bs, any (\(Located _ ai) -> ai == bi) as]

intersectImport
   :: Located ImportDef
   -> Located ImportDef
   -> Maybe ImportIntersection
intersectImport
   (Located locA (ImportDef moduleA impA))
   (Located locB (ImportDef moduleB impB)) =
      if moduleA == moduleB then
         case (impA, impB) of
            (ImpFull, _) ->
               Just (InterModule (Located locB moduleB))

            (_, ImpFull) ->
               Just (InterModule (Located locA moduleA))

            (ImpSelect as, ImpSelect bs) ->
               case intersectIdents as bs of
                  [] ->
                     Nothing
                  others ->
                     Just (InterSelect moduleB others)

            _ -> Nothing
      else
         Nothing

newtype Ident = Ident { inner :: Text }
   deriving (Eq, Ord, Generic)

instance Show Ident where
   show :: Ident -> String
   show = unpack . (.inner)

data Stmt a
   = StmtTypeDef TypeDef
   | StmtFunc (Func a)
   | StmtExtern Extern
   | StmtSystem (System a)
   deriving (Eq, Show, Functor, Foldable, Traversable)

data System a = SysDef SystemDef | SysImpl (SystemImpl a)
   deriving (Eq, Show, Functor, Foldable, Traversable)

data SystemDef = SystemDef
   { location   :: Location
   , modifiers  :: [Modifier]
   , name       :: SystemName
   , entities   :: [QueriedEntity]
   , retType    :: Located Type
   , resources  :: [Located MarkedType]
   }
   deriving (Eq, Show)

newtype QueriedEntity = QueriedEntity { types :: [Located Type] }
   deriving (Eq, Show)

data SystemImpl a = SystemImpl
   { location  :: Location
   , name      :: SystemName
   , entities  :: [EntityPattern a]
   , with      :: Maybe [Pattern a]
   , body      :: Expr a
   }
   deriving (Eq, Show, Functor, Foldable, Traversable)

newtype EntityPattern a = EntityPattern
   { bindings :: [EntPatBinding a]
   }
   deriving (Eq, Show, Functor, Foldable, Traversable)

data EntPatBinding a = EntPatBinding
   { pat       :: Pattern a
   , access    :: BindingAccess
   }
   deriving (Eq, Show, Functor, Foldable, Traversable)

data BindingAccess
   = AccessRead
   | AccessWrite
   deriving (Eq, Show)

data TypeDef = TypeDef
   { location  :: Location
   , modifiers :: [Modifier]
   , name      :: TypeName
   , generics  :: [GenericName]
   , ctors     :: [Ctor]
   }
   deriving (Eq, Show)

data Ctor = Ctor
   { location  :: Location
   , name      :: CtorName
   , payload   :: Payload
   }
   deriving (Eq, Show)

data Payload
   = PUnit
   | PTuple [Located Type]
   | PRecord [Field]
   deriving (Eq, Show)

data Field = Field      -- fieldOne : Int
   { name   :: FieldName   -- field2 : Maybe Bool
   , ty     :: Located Type
   }
   deriving (Eq, Show)

data Type
   = TyGnr GenericName              -- a, b, c...
   | TyCon QualifiedIdent           -- Bool, Int, String
   | TyApp Type Type                -- Maybe a, Either a Int...
   | TyTuple [Type]                 -- (Bool, a, Maybe String)
   | TyFn [MarkedType] [MarkedType] -- fn(Type1, *Type2 ... TypeN) -> TypeRet: parameters, then result slots
   | TyVar Int                      -- t0, t3
   | TyInt TyIntrinsic              -- number, concatenative
   | TyInvalid                      -- <invalid>
   deriving (Eq, Ord, Show)

-- | A parameter or a result with its mark, e.g. @*Vec a@. The mark is how the
--   value is passed, not a part of its type.
data MarkedType = MarkedType
   { mark :: Mark
   , ty   :: Type
   }
   deriving (Eq, Ord, Show)

data Mark
   = Read  -- ^ @T@: the function reads the value, and the caller keeps it
   | Take  -- ^ @*T@: the function owns the value; as a result, it hands one back
   deriving (Eq, Ord, Show)

-- | An unmarked parameter or result.
readOnly :: Type -> MarkedType
readOnly = MarkedType Read

-- | A function type whose unmarked results are split into slots, so that
--   @fn() -> (a, b)@ has one form whether or not its result was known to be a tuple.
functionType :: [MarkedType] -> [MarkedType] -> Type
functionType params results
   | any isTaken results = TyFn params results
   | otherwise           = TyFn params (splitIntoSlots results)

isTaken :: MarkedType -> Bool
isTaken marked = marked.mark == Take

-- | Unmarked results as slots, e.g. one result @(a, b)@ becomes the two slots @a@ and @b@.
splitIntoSlots :: [MarkedType] -> [MarkedType]
splitIntoSlots results = results
   |> concatMap (\result -> resultSlots result.ty)
   |> map readOnly

-- | Changes the type of a parameter or result, keeping its mark.
mapMarked :: (Type -> Type) -> MarkedType -> MarkedType
mapMarked change marked = MarkedType marked.mark (change marked.ty)

-- | Every type of a function type: its parameters, then its results.
functionTypes :: [MarkedType] -> [MarkedType] -> [Type]
functionTypes params results = map (.ty) (params ++ results)

-- | The slots of a result type: @(Int, Console)@ has two, @()@ none, any other type one.
resultSlots :: Type -> [Type]
resultSlots = \case
   TyTuple elements | length elements /= 1 -> elements
   result                                  -> [result]

-- | The type a call returns: @(Int, Console)@ for the results of @-> (Int, *Console)@.
joinResults :: [MarkedType] -> Type
joinResults = \case
   [single] -> single.ty
   results  -> TyTuple (map (.ty) results)

-- | A name together with the module that declares it.
data QualifiedIdent = QualifiedIdent
   { moduleName :: Maybe Module  -- ^ Nothing until the name is resolved
   , name       :: Ident
   }
   deriving (Eq, Ord, Show)

-- | A named type as written in the source, before its module is known.
unresolvedType :: TypeName -> Type
unresolvedType name = TyCon QualifiedIdent { moduleName = Nothing, name = name }

-- | A named type declared in the given module.
typeIn :: Module -> TypeName -> Type
typeIn module' name = TyCon QualifiedIdent { moduleName = Just module', name = name }

data TyIntrinsic
   = TyNumber
   | TyConcat
   | TyBundle
   deriving (Eq, Ord, Show)

-- | An @Intrinsic extern function. The compiler defines it per type instance.
data IntrinsicDecl = IntrinsicDecl
   { name    :: QualifiedIdent  -- ^ e.g. @Std.Ops.opAdd@
   , args    :: [Type]          -- ^ as declared, e.g. @(number, number)@
   , retType :: Type
   }
   deriving (Eq, Show)

-- | A project or library, named in its xast.toml.
type PackageName = Text

-- | The only package that may use @Intrinsic, @number@ and @concatenative@.
stdPackageName :: PackageName
stdPackageName = "std"

-- | Types allowed for @number@.
numberTypeNames :: [TypeName]
numberTypeNames = map Ident
   [ "Size", "USize", "Long", "ULong", "Int", "UInt"
   , "Short", "UShort", "Byte", "UByte", "Float", "Double"
   ]

-- | Allowed for @concatenative@.
stringTypeName :: TypeName
stringTypeName = Ident "String"

-- | Allowed for @concatenative@, with any element type.
listTypeName :: TypeName
listTypeName = Ident "List"

-- | The number types by their full name: a type of another module with the
--   same name, e.g. a user's @Size@, is not a number.
numberTypesQualified :: [QualifiedIdent]
numberTypesQualified = map (stdName ["Num"]) numberTypeNames

-- | @Std.String.String@.
stringTypeQualified :: QualifiedIdent
stringTypeQualified = stdName ["String"] stringTypeName

-- | @Std.List.List@, once Std has it.
listTypeQualified :: QualifiedIdent
listTypeQualified = stdName ["List"] listTypeName

-- | A name declared in a module of Std, e.g. @stdName ["Num"] (Ident "Int")@.
stdName :: [Text] -> Ident -> QualifiedIdent
stdName modules name = QualifiedIdent { moduleName = Just (Module (map Ident ("Std" : modules))), name = name }

-- | @Std.Ecs.Entity@: in a query group it is the entity of the loop, not a term.
entityTypeQualified :: QualifiedIdent
entityTypeQualified = stdName ["Ecs"] (Ident "Entity")

typename :: Type -> String
typename (TyGnr ident) = show ident
typename (TyCon qualified) = show qualified.name
typename (TyTuple xs) = "(" ++ intercalate ", " (map typename xs) ++ ")"
typename (TyFn params results) =
   let shownResults = case results of
         [single] -> markedName single
         _        -> "(" ++ intercalate ", " (map markedName results) ++ ")"
   in "fn(" ++ intercalate ", " (map markedName params) ++ ") -> " ++ shownResults
typename (TyApp head' operand) =
   let (headTy, args) = tyAppSpine head' operand
   in unwords (typename headTy : map typenameArg args)
typename (TyVar n) = "t" ++ show (n `mod` 10)
typename (TyInt TyNumber) = "number"
typename (TyInt TyConcat) = "concatenative"
typename (TyInt TyBundle) = "bundle"
typename TyInvalid = "<invalid>"

-- | A type with @*@ in front if it is taken, e.g. @*Vec a@.
markedName :: MarkedType -> String
markedName marked = case marked.mark of
   Take -> "*" ++ typename marked.ty
   Read -> typename marked.ty

tyAppSpine :: Type -> Type -> (Type, [Type])
tyAppSpine (TyApp innerHead innerOperand) operand =
   let (headTy, args) = tyAppSpine innerHead innerOperand
   in (headTy, args ++ [operand])
tyAppSpine head' operand = (head', [operand])

typenameArg :: Type -> String
typenameArg ty
   | needsParens ty = "(" ++ typename ty ++ ")"
   | otherwise      = typename ty
   where
      needsParens (TyApp _ _) = True
      needsParens (TyFn {})   = True
      needsParens _           = False

-- | What happens at a use that creates a second name for a value.
data OwnershipDecision
   = Move
   | NoMove
      { kind      :: SecondNameKind
      , cause     :: NoMoveCause
      , valueType :: Type    -- ^ picks the clone: a bit copy for @Pod, the @Copyable(fn) function, or field by field
      , outcome   :: NoMoveOutcome
      }
   deriving (Eq, Show)

data NoMoveOutcome
   = Clone
      { inLoop :: Bool -- ^ for @--report-costs@
      }
   | CloneIf
      { inLoop   :: Bool
      , requires :: S.Set Type  -- ^ the generics and inference variables that must be copyable for this clone to exist
      }
   | Reject
   deriving (Eq, Show)

-- | What a type needs in order to be copied.
data CopyRequirement
   = NeverCopyable                  -- ^ some part of the type is not copyable
   | CopyableIf (S.Set Type)        -- ^ copyable once these generics or variables are; empty means always
   deriving (Eq, Show)

instance Semigroup CopyRequirement where
   (<>) :: CopyRequirement -> CopyRequirement -> CopyRequirement
   NeverCopyable <> _                   = NeverCopyable
   _ <> NeverCopyable                   = NeverCopyable
   CopyableIf left <> CopyableIf right  = CopyableIf (S.union left right)

instance Monoid CopyRequirement where
   mempty :: CopyRequirement
   mempty = CopyableIf S.empty

data SecondNameKind
   = Rebound         -- ^ @let b = a@
   | Returned        -- ^ the value is returned, or a result holds it
   | Stored          -- ^ put into a record, list or other value
   | Captured        -- ^ captured by a lambda
   | PassedToTake    -- ^ passed to a @*@ parameter
   | FieldHandedOn   -- ^ a field is bound or handed on, @let g = s.items@
   deriving (Eq, Show)

data NoMoveCause
   = OldNameLive { laterUse :: Location }  -- ^ the old name is used again here, the second marker of the error
   | NotOwned                              -- ^ the name is a bare parameter, so the function owns nothing
   deriving (Eq, Show)