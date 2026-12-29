{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE OverloadedStrings #-}
module Xast.Parser.System where

import Control.Applicative (optional)

import Data.Maybe (isJust, fromMaybe)

import Text.Megaparsec (between, many, some, MonadParsec (lookAhead), sepEndBy1, sepBy)

import Xast.AST
import Xast.Parser.Common
import Xast.Parser.Expr (expr, atomPattern')
import Xast.Parser.Ident (typeIdent)
import Xast.Parser.Modifier (modifierOn, noRepeatedModifiers)
import Xast.Parser.Type (type', markedType)

system :: Parser (System Parsed)
system = do
   hasLabel  <- lookAhead (optional (symbol "@label"))
   modifiers <- many (modifierOn OnSystem) >>= noRepeatedModifiers
   if isJust hasLabel || not (null modifiers)
      then SysDef <$> systemDef modifiers
      else (SysDef <$> systemDef modifiers) <-> (SysImpl <$> systemImpl)

systemDef :: [Modifier] -> Parser SystemDef
systemDef modifiers = withLoc $ do
   _           <- symbol "system"
   name        <- typeIdent
   entities    <- many queriedEntity
   singletons  <- systemSingletons
   _           <- symbol "->"
   retType     <- located type'
   _           <- endOfStmt

   return $ \location -> SystemDef {..}

systemSingletons :: Parser [Located MarkedType]
systemSingletons =
   let optionalSingletons = optional (symbol "with" *> markedType `sepEndBy1` symbol ",")
   in fromMaybe [] <$> optionalSingletons

queriedEntity :: Parser QueriedEntity
queriedEntity = QueriedEntity <$>
   between (symbol "#(") (symbol ")") (located type' `sepEndBy1` symbol ",")

systemImpl :: Parser (SystemImpl Parsed)
systemImpl = withLoc $ do
   _           <- symbol "system"
   name        <- typeIdent
   entities    <- entityPattern `sepBy` symbol ","
   with        <- optional $ symbol "with" *> some atomPattern'
   _           <- symbol "="
   body        <- expr
   _           <- endOfStmt

   return $ \location -> SystemImpl {..}

entityPattern :: Parser (EntityPattern Parsed)
entityPattern = EntityPattern <$> some entPatBinding

entPatBinding :: Parser (EntPatBinding Parsed)
entPatBinding = (`EntPatBinding` AccessRead) <$> atomPattern'