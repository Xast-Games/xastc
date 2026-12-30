module Xast.Codegen.C.Types where

import Data.Text (Text)

import Xast.Lowerer.Types (KirName)

type EcsTag = KirName

data CProgram = CProgram
   { path :: FilePath
   , includes :: [FilePath]  -- ^ headers of other modules it calls
   , declarations :: [CDecl]
   }
   deriving Show

data CDecl 
   = CEcsDeclare EcsDeclaration
   | CEcsExtern EcsDeclaration  -- ^ an id defined in another file: @extern ECS_COMPONENT_DECLARE(Main_Pos);@
   | CStructDef CStructDefinition
   | CTaggedUnionDef CTaggedUnionDefinition
   | CEnumDef CEnumDefinition
   | CFunc CFunction
   | CFuncPrototype CFunction  -- only the signature, so it can be called before its definition
   | CGlob CGlobal
   | CRaw Text  -- ^ C written as it is, e.g. the runtime
   deriving Show

-- | The id of a type in the ECS, declared once and defined in the registration.
data EcsDeclaration = EcsDeclaration
   { kind :: EcsIdKind
   , name :: KirName
   }
   deriving Show

data EcsIdKind
   = EcsComponentId  -- ^ a type with data: @ECS_COMPONENT_DECLARE(Main_Pos);@
   | EcsTagId        -- ^ a type without data: @ECS_TAG_DECLARE(Main_Enemy);@
   | EcsSystemId     -- ^ a system: @ECS_SYSTEM_DECLARE(Main_Move);@
   deriving (Eq, Show)

data CTaggedUnionDefinition = CTaggedUnionDefinition
   { name         :: Text
   , tagType      :: CType             -- tag
   , unionTypes   :: [(Text, CType)]  -- data
   }
   deriving Show

data CStructDefinition = CStructDefinition
   { name   :: Text
   , fields :: [(Text, CType)]
   }
   deriving Show

-- | A type kept in an integer of a fixed size, and constants for its values.
data CEnumDefinition = CEnumDefinition
   { name      :: Text
   , storage   :: CType   -- ^ e.g. @uint8_t@, so the size does not depend on the C compiler
   , variants  :: [Text]
   }
   deriving Show

data CFunction = CFunction
   { linkage :: CLinkage
   , ty      :: CType
   , name    :: Text
   , args    :: [CFuncArg]
   , body    :: [CStmt]
   }
   deriving Show

data CLinkage
   = CExternal            -- visible to other translation units
   | CStatic              -- seen only in its translation unit
   | CStaticInline        -- static inline, for a function defined in a header
   | CStaticAlwaysInline  -- static inline, inlined at every call
   deriving Show

data CFuncArg = CFuncArg
   { ty   :: CType
   , name :: Text
   }
   deriving Show

data CGlobal = CGlobal
   { ty     :: CType
   , name   :: Text
   , expr   :: Maybe CExpr
   }
   deriving Show

data CType
   = CVoid     -- void
   | CSize     -- ptrdiff_t
   | CUSize    -- size_t
   | CLong     -- int64_t
   | CInt      -- int32_t
   | CShort    -- int16_t
   | CByte     -- int8_t
   | CULong    -- uint64_t
   | CUInt     -- uint32_t
   | CUShort   -- uint16_t
   | CUByte    -- uint8_t
   | CFloat    -- float
   | CDouble   -- double
   | CPointer CType
   | CStruct Text
   deriving Show

data CExpr
   = CVar Text
   | CIntLit Integer
   | CFloatLit Double
   | CStringLit Text
   | CInvoke
      { callee    :: CExpr
      , arguments :: [CArg]
      }
   | CBinary
      { binaryOperator :: CBinOp
      , left           :: CExpr
      , right          :: CExpr
      }
   | CUnary
      { unaryOperator :: CUnOp
      , operand       :: CExpr
      }
   | CAssign
      { target :: CExpr
      , value  :: CExpr
      }
   | CMember  -- object.member
      { object :: CExpr
      , member :: Text
      }
   | CCompound  -- (type){ .field = value, ... }, or just { ... } without a type
      { compoundType :: Maybe CType
      , initializers :: [(Text, CExpr)]  -- ^ designator, e.g. @as.Some@, and value
      }
   | CInitList [CExpr]  -- { a, b, c }: the elements of an array, in order
   | CConditional  -- condition ? whenTrue : whenFalse
      { condition :: CExpr
      , whenTrue  :: CExpr
      , whenFalse :: CExpr
      }
   deriving Show

data CArg
   = CExprArg CExpr
   | CTypeArg CType
   deriving Show

data CBinOp
   = Add | Sub | Mul | Div | Mod
   | Eq | Ne | Lt | Le | Gt | Ge
   | And | Or
   | BitAnd | BitOr | BitXor | Shl | Shr
   deriving Show

data CUnOp
   = Neg
   | Not
   | AddrOf
   | Deref
   deriving Show

data CStmt
   = CBlock [CStmt]
   | CReturn (Maybe CExpr)
   | CIf
      { condition  :: CExpr
      , thenBranch :: [CStmt]
      , elseBranch :: Maybe [CStmt]
      }
   | CWhile
      { condition :: CExpr
      , body      :: CStmt
      }
   -- | @for (int32_t counter = 0; counter < count; counter++) { ... }@
   | CFor
      { counter  :: Text
      , count    :: CExpr
      , loopBody :: [CStmt]
      }
   | CBreak
   | CExprStmt CExpr
   | CDeclStmt
      { ty          :: CType
      , name        :: Text
      , initializer :: Maybe CExpr
      }
   | CSwitch
      { scrutinee     :: CExpr
      , cases         :: [(CExpr, [CStmt])]
      , defaultBranch :: CDefaultBranch
      }
   deriving Show

data CDefaultBranch
   = CDefaultUnreachable
   | CDefaultStmts [CStmt]
   deriving Show