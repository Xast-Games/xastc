{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
module Xast.Parser.Literal where

import qualified Text.Megaparsec.Char.Lexer as L

import Data.Text (Text, pack)

import Text.Megaparsec
import Text.Megaparsec.Char (alphaNumChar, char, char', string, string')

import Xast.AST
import Xast.Parser.Common (Parser, lexeme)

literal :: Parser Literal
literal = choice
   [ LitString <$> stringLiteral
   , LitChar   <$> charLiteral
   , LitFloat  <$> floatLiteral
   , LitDouble <$> doubleLiteral
   , LitInt    <$> intLiteral
   ]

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
