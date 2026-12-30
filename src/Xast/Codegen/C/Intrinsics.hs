{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
module Xast.Codegen.C.Intrinsics where

import qualified Data.Map as M

import Data.Text (Text)

import Xast.AST
import Xast.Codegen.C.Types
import Xast.Utils.Generic (todo__, unreachableWith)

-- | The C function body of one intrinsic instance.
type IntrinsicBody = IntrinsicSite -> [CStmt]

-- | What a body is built from, e.g. for @opAdd@ on @Int@.
data IntrinsicSite = IntrinsicSite
   { params      :: [CExpr]  -- ^ C function parameters
   , operandType :: Type     -- ^ the type of the first parameter, e.g. @Int@
   , resultType  :: Type     -- ^ e.g. @Bool@ for @opEq@
   }

-- | The C body of every intrinsic in 'Xast.Intrinsics.intrinsicArities'.
intrinsicBodies :: M.Map FunctionName IntrinsicBody
intrinsicBodies = M.fromList
   [ (Ident "opAdd",        binary (arithmetic Add))
   , (Ident "opSub",        binary (arithmetic Sub))
   , (Ident "opMul",        binary (arithmetic Mul))
   , (Ident "opDiv",        binary (arithmetic Div))
   , (Ident "opMod",        binary (integral Mod))
   , (Ident "opBitwiseAnd", binary (integral BitAnd))
   , (Ident "opBitwiseOr",  binary (integral BitOr))
   , (Ident "opBitwiseXor", binary (integral BitXor))
   , (Ident "opShiftLeft",  binary (integral Shl))
   , (Ident "opShiftRight", binary (integral Shr))
   , (Ident "opEq",         binary (comparison Eq))
   , (Ident "opNeq",        binary (comparison Ne))
   , (Ident "opLt",         binary (comparison Lt))
   , (Ident "opGt",         binary (comparison Gt))
   , (Ident "opLe",         binary (comparison Le))
   , (Ident "opGe",         binary (comparison Ge))
   , (Ident "opAnd",        binary (logical And))
   , (Ident "opOr",         binary (logical Or))
   , (Ident "opNeg",        unary negation)
   , (Ident "opNot",        unary logicalNot)
   , (Ident "printInt",     printInt)
   , (Ident "min",          binary smaller)
   , (Ident "max",          binary larger)
   , (Ident "abs",          unary absolute)
   , (Ident "clamp",        ternary clampBetween)
   ]

-- | Prints a number and a new line. The console parameter is zero-sized,
--   so only the number is left.
printInt :: IntrinsicBody
printInt site = case site.params of
   [number] -> [CExprStmt (callPrintf "%d\n" number)]
   _        -> unreachableWith "printInt without one number parameter"

callPrintf :: Text -> CExpr -> CExpr
callPrintf format value = CInvoke
   { callee    = CVar "printf"
   , arguments = [CExprArg (CStringLit format), CExprArg value]
   }

-- | Two parameters; the body returns one expression.
binary :: (IntrinsicSite -> CExpr -> CExpr -> CExpr) -> IntrinsicBody
binary operation site = case site.params of
   [left, right] -> returning (operation site left right)
   _             -> unreachableWith "a binary intrinsic instance without two parameters"

-- | Three parameters; the body returns one expression.
ternary :: (IntrinsicSite -> CExpr -> CExpr -> CExpr -> CExpr) -> IntrinsicBody
ternary operation site = case site.params of
   [first, second, third] -> returning (operation site first second third)
   _                      -> unreachableWith "a ternary intrinsic instance without three parameters"

-- | One parameter; the body returns one expression.
unary :: (IntrinsicSite -> CExpr -> CExpr) -> IntrinsicBody
unary operation site = case site.params of
   [operand] -> returning (operation site operand)
   _         -> unreachableWith "a unary intrinsic instance without one parameter"

returning :: CExpr -> [CStmt]
returning result = [CReturn (Just result)]

-- | A C operator that exists for every number type.
arithmetic :: CBinOp -> IntrinsicSite -> CExpr -> CExpr -> CExpr
arithmetic operator _ = CBinary operator

-- | A C operator that exists for integer types only, e.g. @%@.
integral :: CBinOp -> IntrinsicSite -> CExpr -> CExpr -> CExpr
integral operator site left right
   | isIntegralType site.operandType = CBinary operator left right
   | otherwise = todo__
      ("C operator " ++ show operator ++ " does not exist for `" ++ typename site.operandType ++ "`")

-- | A C comparison, whose int result becomes a Bool.
comparison :: CBinOp -> IntrinsicSite -> CExpr -> CExpr -> CExpr
comparison operator site left right =
   boolFromCondition site.resultType (CBinary operator left right)

-- | A C logical operator on two Bools.
logical :: CBinOp -> IntrinsicSite -> CExpr -> CExpr -> CExpr
logical operator site left right =
   let condition = CBinary operator (isTrue site.operandType left) (isTrue site.operandType right)
   in boolFromCondition site.resultType condition

-- | @left < right ? left : right@
smaller :: IntrinsicSite -> CExpr -> CExpr -> CExpr
smaller _ left right = choose (CBinary Lt left right) left right

-- | @left > right ? left : right@
larger :: IntrinsicSite -> CExpr -> CExpr -> CExpr
larger _ left right = choose (CBinary Gt left right) left right

-- | @value < 0 ? -value : value@; an unsigned number is its own.
absolute :: IntrinsicSite -> CExpr -> CExpr
absolute site value
   | isUnsignedType site.operandType = value
   | otherwise = choose (CBinary Lt value (CIntLit 0)) (CUnary Neg value) value

-- | @value < low ? low : (value > high ? high : value)@
clampBetween :: IntrinsicSite -> CExpr -> CExpr -> CExpr -> CExpr
clampBetween _ low high value =
   let belowHigh = choose (CBinary Gt value high) high value
   in choose (CBinary Lt value low) low belowHigh

choose :: CExpr -> CExpr -> CExpr -> CExpr
choose condition whenTrue whenFalse = CConditional
   { condition = condition
   , whenTrue  = whenTrue
   , whenFalse = whenFalse
   }

negation :: IntrinsicSite -> CExpr -> CExpr
negation _ = CUnary Neg

logicalNot :: IntrinsicSite -> CExpr -> CExpr
logicalNot site operand =
   boolFromCondition site.resultType (CUnary Not (isTrue site.operandType operand))

-- | A number type that is not a floating-point one.
isIntegralType :: Type -> Bool
isIntegralType = \case
   TyCon qualified -> qualified.name `elem` numberTypeNames && qualified.name `notElem` floatingTypeNames
   _               -> False

floatingTypeNames :: [TypeName]
floatingTypeNames = [Ident "Float", Ident "Double"]

isUnsignedType :: Type -> Bool
isUnsignedType = \case
   TyCon qualified -> qualified.name `elem` unsignedTypeNames
   _               -> False

unsignedTypeNames :: [TypeName]
unsignedTypeNames = map Ident ["USize", "ULong", "UInt", "UShort", "UByte"]

-- | Converts a C condition to Bool by its constructors, so the result does not
--   depend on the order of @False@ and @True@ in @Std.Bool@.
boolFromCondition
   :: Type   -- ^ the monomorphic Bool type, e.g. @Std_Bool_Bool@
   -> CExpr  -- ^ the C condition
   -> CExpr
boolFromCondition boolType condition = CConditional
   { condition = condition
   , whenTrue  = boolCtor boolType "True"
   , whenFalse = boolCtor boolType "False"
   }

-- | The C condition that a Bool is @True@.
isTrue :: Type -> CExpr -> CExpr
isTrue boolType value = CBinary Eq value (boolCtor boolType "True")

-- | A mangled Bool constructor, e.g. @Std_Bool_Bool_True@.
boolCtor
   :: Type  -- ^ the monomorphic Bool type
   -> Text  -- ^ the constructor's own name
   -> CExpr
boolCtor boolType ctorName = case boolType of
   TyCon qualified -> CVar (qualified.name.inner <> "_" <> ctorName)
   other           -> unreachableWith ("a Bool of an intrinsic has type " ++ typename other)
