module Xast.Error.Types where

import Data.Text (Text)
import Data.Void (Void)

import Text.Megaparsec (ParseErrorBundle, SourcePos)

import Toml (TomlDecodeError)

import Xast.AST

data SemReport
   = SemWarning SemWarning
   | SemError SemError

class ToSemError a where
   toSemError :: a -> SemError

instance ToSemError SemError where
   toSemError :: SemError -> SemError
   toSemError = id

data SemError
   = SEImportError ImportError
   | SERedeclarationError RedeclarationError
   | SEModifierError ModifierError
   | SEShadowingError ShadowingError
   | SEUndefinedError UndefinedError
   | SEDefinitionError DefinitionError
   | SETypeCheckError TypeCheckError
   | SEOwnershipError OwnershipError
   | SESystemError SystemError
   | SENotImplemented
      { location :: Location  -- ^ the construct that the compiler cannot handle yet
      , feature  :: String
      }
   deriving Show

data ImportError
   = SESelfImportError
      { moduleName         :: Module
      , definitionLocation :: Location  -- ^ the module header
      , location           :: Location  -- ^ the import of the module itself
      }
   | SECyclicImportError
      { cycle    :: [Module]  -- ^ modules of the cycle, in import order
      , location :: Location
      }
   | SEMissingModule
      { moduleName :: Module
      , location   :: Location
      }
   | SEMissingImports
      { moduleName   :: Module      -- ^ the imported module
      , location     :: Location
      , missingNames :: [Ident]     -- ^ imported names the module does not declare
      }
   | SEPrivateImports
      { moduleName   :: Module      -- ^ the imported module
      , location     :: Location
      , privateNames :: [Ident]     -- ^ imported names the module does not export
      }
   | SEInvalidExport
      { moduleName   :: Module
      , location     :: Location
      , invalidNames :: [Ident]     -- ^ exported names the module does not declare
      }
   | SEExportedCtorAlone
      { location :: Location
      , ctorName :: CtorName
      , typeName :: TypeName        -- ^ the type to export it through, e.g. @Option(Some)@
      }
   | SEInvalidExportMembers
      { location :: Location
      , typeName :: TypeName
      , members  :: [Ident]         -- ^ listed names that are not its constructors or fields
      }
   | SEAmbiguousAlias
      { alias          :: Ident
      , firstLocation  :: Location
      , secondLocation :: Location
      }
   | SEAmbiguousImport
      { name           :: Ident
      , firstLocation  :: Location
      , secondLocation :: Location
      }
   | SEImportDeclConflict
      { name                :: Ident
      , importLocation      :: Location
      , declarationLocation :: Location
      }
   deriving Show

instance ToSemError ImportError where
  toSemError :: ImportError -> SemError
  toSemError = SEImportError

data RedeclarationError
   = SETypeRedeclaration
      { name             :: Ident
      , previousLocation :: Location  -- ^ the first declaration
      , location         :: Location  -- ^ the redeclaration
      }
   | SEFnRedeclaration
      { name             :: Ident
      , previousLocation :: Location
      , location         :: Location
      }
   | SEExternFnRedeclaration
      { name             :: Ident
      , previousLocation :: Location
      , location         :: Location
      }
   | SEExternTypeRedeclaration
      { name             :: Ident
      , previousLocation :: Location
      , location         :: Location
      }
   | SESystemRedeclaration
      { name             :: Ident
      , previousLocation :: Location
      , location         :: Location
      }
   | SECtorRedeclaration
      { name             :: Ident
      , previousLocation :: Location
      , location         :: Location
      }
   deriving Show

instance ToSemError RedeclarationError where
  toSemError :: RedeclarationError -> SemError
  toSemError = SERedeclarationError

-- | A modifier used where it does not fit.
data ModifierError
   = SEInvalidTagType
      { location :: Location
      , typeName :: TypeName
      }
   | SETagResourceConflict
      { location :: Location
      , typeName :: TypeName
      }
   | SEPermanentNotResource
      { location :: Location
      , typeName :: TypeName
      }
   | SEPermanentWithData
      { location :: Location
      , typeName :: TypeName
      }
   | SEUnknownIntrinsic
      { location :: Location
      , name     :: FunctionName  -- ^ not defined by the compiler
      }
   | SEIntrinsicOutsideStd
      { location :: Location
      , name     :: FunctionName
      }
   | SEIntrinsicArityMismatch
      { location      :: Location
      , name          :: FunctionName
      , expectedArity :: Int  -- ^ from the compiler's definition
      , actualArity   :: Int  -- ^ from the declaration
      }
   | SEPodWithDrop
      { location :: Location
      , typeName :: TypeName
      }
   | SECopyableWithDrop
      { location :: Location
      , typeName :: TypeName  -- ^ has @Drop, so it must name its copy function
      }
   | SECopyableExtern
      { location :: Location
      , typeName :: TypeName  -- ^ an extern type, whose fields are unknown
      }
   | SEInvalidPod
      { location :: Location
      , typeName :: TypeName
      , problem  :: PodProblem
      }
   | SENotCopyableField
      { location  :: Location
      , typeName  :: TypeName
      , fieldType :: Type
      }
   | SEUnknownOwnershipFunction
      { location     :: Location
      , typeName     :: TypeName
      , functionName :: FunctionName  -- ^ named by @Copyable(fn) or @Drop(fn)
      }
   | SECopyFunctionSignature
      { location     :: Location
      , functionName :: FunctionName
      , copiedType   :: Type          -- ^ the function must be @fn(T) -> T@ for this type
      }
   | SEDropFunctionSignature
      { location     :: Location
      , functionName :: FunctionName
      , droppedType  :: Type          -- ^ the function must be @fn(*T) -> ()@ for this type
      }
   deriving Show

-- | Why a type cannot be @Pod.
data PodProblem
   = PodGeneric                 -- ^ it has type parameters
   | PodSumWithFields           -- ^ several constructors, some with fields
   | PodNotPodField Type        -- ^ a field that is not @Pod
   | PodZeroSizedField Type     -- ^ a field that has no data
   deriving Show

instance ToSemError ModifierError where
   toSemError :: ModifierError -> SemError
   toSemError = SEModifierError

-- | A local binding that reuses a name already bound.
data ShadowingError
   = SEDuplicateBinding
      { name             :: Ident
      , previousLocation :: Location  -- ^ the first binding
      , location         :: Location  -- ^ the duplicate binding
      }
   | SEShadowedBinding
      { name          :: Ident
      , outerLocation :: Location  -- ^ the binding being shadowed
      , location      :: Location  -- ^ the shadowing binding
      }
   deriving Show

instance ToSemError ShadowingError where
   toSemError :: ShadowingError -> SemError
   toSemError = SEShadowingError

-- | A use of a name that is not declared.
data UndefinedError
   = SEUndefinedVar
      { location :: Location
      , name     :: Ident
      }
   | SEUndefinedCon
      { location :: Location
      , name     :: Ident
      }
   | SEUndefinedType
      { location :: Location
      , name     :: Ident
      }
   | SEUndefinedAlias
      { file  :: FilePath
      , alias :: Ident
      }
   deriving Show

instance ToSemError UndefinedError where
   toSemError :: UndefinedError -> SemError
   toSemError = SEUndefinedError

-- | A value that needs a second name, but is not copyable.
data OwnershipError
   = SESecondNameNotCopyable
      { location  :: Location        -- ^ the use that would need a copy
      , kind      :: SecondNameKind
      , cause     :: NoMoveCause     -- ^ the later use, or a parameter that owns nothing
      , valueType :: Type
      }
   | SEHandBackBroken
      { location   :: Location            -- ^ the value in the result slot
      , function   :: Maybe FunctionName  -- ^ Nothing for a lambda
      , resultType :: Type                -- ^ the type of the @*@ result
      , problem    :: HandBackProblem
      }
   deriving Show

-- | Why the value in a @*@ result slot is not the parameter it is paired with.
data HandBackProblem
   = HandsBackFreshValue        -- ^ a new value, or a call that does not hand the parameter back
   | HandsBackOtherParameter    -- ^ another parameter than the paired one
   | HandsBackCopy              -- ^ a copy: the parameter is used again later
   deriving (Eq, Show)

instance ToSemError OwnershipError where
   toSemError :: OwnershipError -> SemError
   toSemError = SEOwnershipError

-- | A system signature that does not fit the ECS.
data SystemError
   = SEUnmarkedResource
      { location     :: Location  -- ^ the resource after @with@
      , resourceType :: Type
      }
   | SEResourceInQuery
      { location      :: Location  -- ^ the component in @#(…)@
      , componentType :: Type
      }
   | SEOnlyEntityInGroup
      { location :: Location  -- ^ the first type of the group
      }
   | SEUnmarkedZeroSized
      { location      :: Location  -- ^ the component in @#(…)@
      , componentType :: Type
      }
   | SEResultSlotCount
      { location      :: Location  -- ^ the result type
      , name          :: SystemName
      , expectedSlots :: Int       -- ^ one per query group, then one per @*@ resource
      , actualSlots   :: Int
      }
   | SEInvalidGroupSlot
      { location :: Location  -- ^ the result type
      , name     :: SystemName
      , group    :: Int       -- ^ the query group, counted from 1
      , problem  :: GroupSlotProblem
      }
   | SEInvalidResourceSlot
      { location     :: Location  -- ^ the result type
      , name         :: SystemName
      , resourceType :: Type      -- ^ the @*@ resource of the slot
      , slotType     :: Type
      }
   -- | @Option@ of a @Permanent resource, which can be neither removed nor created.
   | SEOptionalPermanent
      { location     :: Location  -- ^ the result type
      , name         :: SystemName
      , resourceType :: Type
      }
   -- | @Option@ in the slot of a @*@ resource of a system with a query group.
   | SERemovalWithGroup
      { location     :: Location  -- ^ the result type
      , name         :: SystemName
      , resourceType :: Type
      }
   | SEInvalidBundle
      { location   :: Location  -- ^ where the bundle is given, e.g. the call of @spawn@
      , bundleType :: Type
      , reason     :: BundleProblem
      }
   deriving Show

-- | Why a value given as a @bundle@, e.g. to @spawn@, is not components.
data BundleProblem
   = RepeatedInBundle Type  -- ^ written twice in one tuple
   | ResourceInBundle Type
   | UnmarkedInBundle Type  -- ^ a type without data and without @Tag
   | NotAComponent Type     -- ^ a number, a tuple or a function
   deriving (Eq, Show)

-- | Why the slot of a query group is not the components the group writes.
data GroupSlotProblem
   = NotInGroup Type     -- ^ the group does not query it
   | WrittenTwice Type
   | WrittenMarker Type  -- ^ a tag or another type without data
   | WrittenEntity
   deriving (Eq, Show)

instance ToSemError SystemError where
   toSemError :: SystemError -> SemError
   toSemError = SESystemError

-- | A declaration and its implementations that do not pair up.
data DefinitionError
   = SEIntrinsicTypeOutsideStd
      { location :: Location     -- ^ the type that uses it
      , kind     :: TyIntrinsic
      }
   | SEHandedBackWithoutTake
      { location   :: Location
      , resultType :: Type      -- ^ a @*@ result with no @*@ parameter of its type
      }
   | SEMissingFnDef
      { location :: Location  -- ^ the implementation without a declaration
      , name     :: Ident
      }
   | SEExtraFnDef
      { location       :: Location    -- ^ the redundant implementation
      , name           :: Ident
      , otherLocations :: [Location]  -- ^ the other implementations
      }
   | SEMissingFnImpls
      { location :: Location  -- ^ the declaration without an implementation
      , name     :: Ident
      }
   | SEMissingSystemDef
      { location :: Location  -- ^ the implementation without a declaration
      , name     :: Ident
      }
   | SEExtraSystemDef
      { location       :: Location    -- ^ the redundant implementation
      , name           :: Ident
      , otherLocations :: [Location]  -- ^ the other implementations
      }
   | SEMissingSystemImpls
      { location :: Location  -- ^ the declaration without an implementation
      , name     :: Ident
      }
   deriving Show

instance ToSemError DefinitionError where
   toSemError :: DefinitionError -> SemError
   toSemError = SEDefinitionError

data FieldType
   = TupleField
   | RecordField
   deriving Show

-- | An expression or pattern of the wrong type.
data TypeCheckError
   = SEIntegerOutOfBounds
      { location :: Location
      , intKind  :: IntKind
      , value    :: Integer
      , bounds   :: (Integer, Integer)  -- ^ lowest and highest value of the kind
      }
   | SETypeError
      { location :: Location
      , expected :: Type
      , actual   :: Type
      }
   | SEListElementTypeMismatch
      { firstLocation :: Location  -- ^ the first element, which sets the list type
      , firstType     :: Type
      , otherLocation :: Location  -- ^ the element of another type
      , otherType     :: Type
      }
   | SEThenElseTypeMismatch
      { thenLocation :: Location
      , thenType     :: Type
      , elseLocation :: Location
      , elseType     :: Type
      }
   | SEInfiniteType
      { location  :: Location
      , typeVar   :: Int   -- ^ id of the type variable
      , boundType :: Type  -- ^ the type it would be bound to, which contains it
      }
   | SEUnsatisfiedConstraint
      { location   :: Location
      , constraint :: TyIntrinsic  -- ^ what the type had to be, e.g. @number@
      , origin     :: Location     -- ^ where the constraint comes from, e.g. an operator
      , actual     :: Type
      }
   | SEAmbiguousConstraint
      { location   :: Location     -- ^ where the constraint comes from
      , constraint :: TyIntrinsic
      }
   -- | An argument other than @()@ given to a function without parameters.
   | SETooManyArgs
      { location     :: Location  -- ^ the call
      , functionType :: Type
      }
   | SENotAFunction
      { location  :: Location
      , valueType :: Type
      }
   | SECtorArityMismatch
      { location      :: Location
      , name          :: Ident
      , expectedArity :: Int
      , actualArity   :: Int
      }
   | SEFnArityMismatch
      { location      :: Location
      , name          :: Ident
      , expectedArity :: Int
      , actualArity   :: Int
      }
   | SESystemArityMismatch
      { location      :: Location
      , name          :: Ident
      , expectedArity :: Int
      , actualArity   :: Int
      }
   | SEUnknownField
      { location  :: Location
      , ctorName  :: CtorName
      , fieldName :: FieldName
      }
   | SEMissingFields
      { location :: Location
      , ctorName :: CtorName
      , missing  :: [FieldName]  -- ^ the fields no assignment names
      }
   | SEDuplicateField
      { location  :: Location  -- ^ of the repeated assignment
      , ctorName  :: CtorName
      , fieldName :: FieldName
      }
   | SEHiddenField
      { location  :: Location
      , typeName  :: QualifiedIdent
      , fieldName :: FieldName
      }
   | SEHiddenPositionalField
      { location :: Location
      , typeName :: QualifiedIdent
      , index    :: Int
      }
   | SENotARecordType
      { location  :: Location
      , valueType :: Type
      }
   | SENotATupleType
      { location  :: Location
      , valueType :: Type
      }
   | SEAmbiguousFieldAccess
      { fieldType  :: FieldType
      , location   :: Location
      , ctorName   :: CtorName
      , otherCtors :: [CtorName]  -- ^ the other constructors of its type
      }
   | SEInvalidTupleIndex
      { location  :: Location
      , tupleType :: Type
      , index     :: Int
      }
   | SENonExhaustiveMatch
      { location     :: Location
      , missingCases :: [Text]  -- ^ values no arm matches, e.g. @Some Square@
      }
   | SEDoubtfulPattern
      { location     :: Location
      , missingCases :: [Text]  -- ^ values the @let@ or lambda pattern does not match
      }
   deriving Show

instance ToSemError TypeCheckError where
   toSemError :: TypeCheckError -> SemError
   toSemError = SETypeCheckError

data SemWarning
   = SWUnusedImport Module
   | SWDeadCode Ident
   | SWRedundantImport ImportIntersection
   | SWMisplacedPrime
      { location :: Location
      , name     :: Ident   -- ^ e.g. @map'wrong@
      }
   | SWFunctionGayness
      { location  :: Location
      , name      :: Ident
      , argsCount :: Int
      }
   | SWUnreachableClause
      { location :: Location  -- ^ the clause or the pattern of the arm
      }
   deriving Show

data XastError
   = XastParseError (ParseErrorBundle Text Void)
   | XastTomlDecodeError
      { file        :: FilePath
      , decodeError :: TomlDecodeError
      }
   | XastSemAnalyzeError SemError
   | XastFileNotFound
      { file      :: FilePath
      , directory :: FilePath
      }
   | XastModuleNotFound
      { moduleName :: Module
      , directory  :: FilePath
      }
   | XastModuleNameMismatch
      { location :: Location  -- ^ the module header
      , expected :: Module    -- ^ the module the file path stands for
      , declared :: Module    -- ^ the module the header names
      }
   | XastNotImplemented
      { feature  :: String           -- ^ what the compiler does not support yet, e.g. @tuple patterns@
      , position :: Maybe SourcePos  -- ^ where the program asks for it, if known
      }
   | XastStdNotFound
      { directories :: [FilePath]  -- ^ where Std was looked for
      }
   | XastCompilerNotFound
      { compiler :: String  -- ^ e.g. @gcc@
      }
   | XastGeneratedCodeRejected
      { compiler        :: String
      , outputDirectory :: FilePath
      }
   | XastPackageCycle
      { packages :: [PackageName]  -- ^ the cycle, first package repeated at the end
      }
   | XastDuplicateModule
      { moduleName     :: Module
      , firstPackage   :: PackageName
      , secondPackage  :: PackageName
      }
   | XastAppError AppError
   | XastFlecsNotFound
   | XastFlecsSourceNotFound
      { directory :: FilePath  -- ^ the directory of @flecs.h@, which has no @flecs.c@
      }
   | XastLinkFailed
      { compiler :: String
      , program  :: FilePath  -- ^ e.g. @build/hello@
      }
   deriving Show

-- | A mistake in the @[app]@ table of xast.toml, or a system it cannot run.
data AppError
   = AppUnknownPipeline
      { system   :: Text  -- ^ e.g. @Main.Move@
      , pipeline :: Text  -- ^ as its @Pipeline names it
      }
   | AppNoPipeline
      { system :: Text
      }
   | AppUnknownDefaultPipeline
      { pipeline :: Text
      }
   | AppPipelineDeclaredTwice
      { pipeline :: Text
      }
   deriving Show
