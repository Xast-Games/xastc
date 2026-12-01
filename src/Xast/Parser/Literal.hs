{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
module Xast.Parser.Literal where

import qualified Text.Megaparsec.Char.Lexer as L

import Data.Text (Text, pack)

import Text.Megaparsec
import Text.Megaparsec.Char (alphaNumChar, char, char', digitChar, string, string')

import Xast.AST
import Xast.Parser.Common (Parser, lexeme, symbol)

literal :: Parser Literal
literal = choice
   [ LitString <$> stringLiteral
   , LitChar   <$> charLiteral
   , numericLiteral
   ]

numericLiteral :: Parser Literal
numericLiteral = choice
   [ LitFloat  <$> floatLiteral
   , LitDouble <$> doubleLiteral
   , LitInt    <$> intLiteral
   ]

-- | A number with a @-@ before it, as written in a pattern.
negativeLiteral :: Parser Literal
negativeLiteral = do
   _ <- try (symbol "-" <* lookAhead digitChar)
   number <- numericLiteral
   maybe empty pure (negateLiteral number)

-- | The literal of the opposite sign, if it is a number.
negateLiteral :: Literal -> Maybe Literal
negateLiteral = \case
   LitInt integer    -> Just (LitInt IntLiteral { kind = integer.kind, value = negate integer.value })
   LitFloat number   -> Just (LitFloat (negate number))
   LitDouble number  -> Just (LitDouble (negate number))
   LitString _       -> Nothing
   LitChar _         -> Nothing

-- | Fails when a letter, digit or underscore is stuck to a number, e.g. @0b102@.
numberEnd :: Parser ()
numberEnd = notFollowedBy (alphaNumChar <|> char '_')

decimalLiteral :: Parser Int
decimalLiteral = lexeme (L.decimal <* numberEnd)

intLiteral :: Parser IntLiteral
intLiteral = lexeme $ do
   (isHex, value :: Integer) <- choice
      [ (False,) <$> try (string "0b" *> L.binary)
      , (True,)  <$> (string "0x" *> L.hexadecimal)
      , (False,) <$> (string "0o" *> L.octal)
      , (False,) <$> L.decimal
      ]

   let sep = if isHex then "_" else mempty

   kind <- choice
      [ USize  <$ string' (sep <> "uz")
      , ULong  <$ string' (sep <> "ul")
      , UShort <$ string' (sep <> "us")
      , UByte  <$ string' (sep <> "ub")
      , UInt   <$ string' (sep <> "u")
      , Size   <$ string' (sep <> "z")
      , Long   <$ string' (sep <> "l")
      , Short  <$ string' (sep <> "s")
      , Byte   <$ string' (sep <> "b")
      , pure Int
      ]

   numberEnd

   return IntLiteral {..}

-- Only the number is under `try`: text stuck to it is an error, not another literal.
doubleLiteral :: Parser Double
doubleLiteral = lexeme (try L.float <* numberEnd)

floatLiteral :: Parser Float
floatLiteral = lexeme (try (L.float <* char' 'f') <* numberEnd)

charLiteral :: Parser Char
charLiteral = lexeme $ between (char '\'') (char '\'') L.charLiteral

stringLiteral :: Parser Text
stringLiteral = pack <$> lexeme lit
   where lit = char '\"' *> manyTill L.charLiteral (char '\"')
