module Errors where

import qualified Data.ByteString.Lazy.Char8 as LazyBytes

import Data.List (isInfixOf)

import Test.HUnit

import Xast.Error.Pretty (Status (..), ToDiagnostic (toDiagnostic), resultJson)
import Xast.Error.Types (XastError (..))
import Xast.Utils.Pretty (blue, bold, withoutColors)

tests :: Test
tests = TestList
   [ TestLabel "colors are taken out of a text" $ TestCase $
      assertEqual "text" "Undefined variable: y" (withoutColors ("Undefined variable: " <> show (bold (blue "y"))))

   , TestLabel "a text without colors stays as it is" $ TestCase $
      assertEqual "text" "a [b] m" (withoutColors "a [b] m")

   , TestLabel "JSON has no colors" $ TestCase $
      assertBool "an escape code in JSON" (not (LazyBytes.elem '\ESC' (jsonOf (XastCompilerNotFound (show (blue "cc"))))))

   , TestLabel "JSON is one line" $ TestCase $
      assertEqual "lines" 1 (length (LazyBytes.lines (jsonOf (XastStdNotFound ["a", "b"]))))

   , TestLabel "a command that reported nothing still gives its status" $ TestCase $
      assertEqual "JSON" "{\"reports\":[],\"status\":\"success\"}" (LazyBytes.unpack (resultJson Succeeded mempty))

   , TestLabel "a failed command gives the error status" $ TestCase $
      assertBool "no error status" ("\"status\":\"error\"" `isInfixOf` LazyBytes.unpack (jsonOf (XastStdNotFound ["a"])))

   , TestLabel "JSON has the message of the error" $ TestCase $
      assertBool "the message is missing"
         ("\"message\":\"C compiler `cc` not found\"" `isInfixOf` LazyBytes.unpack (jsonOf (XastCompilerNotFound "cc")))
   ]

jsonOf :: XastError -> LazyBytes.ByteString
jsonOf = resultJson Failed . toDiagnostic
