{-# LANGUAGE LambdaCase #-}
{-# OPTIONS_GHC -Wno-orphans #-}
module Xast.Error.Pretty where

import qualified Data.Aeson.Key as Key
import qualified Data.ByteString.Lazy.Char8 as LazyBytes
import qualified Xast.Utils.List as L

import Control.Monad (when)

import Data.Aeson (encode, object, (.=))
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (intercalate)
import Data.Text (Text, pack, unpack)
import Data.Void (Void)

import Error.Diagnose
import Error.Diagnose.Compat.Megaparsec (HasHints (hints), errorDiagnosticFromBundle)

import Text.Megaparsec

import Toml (prettyTomlDecodeError)

import Xast.AST
import Xast.Error.Types
import Xast.Utils.Pretty 

instance HasHints Void String where
   hints :: Void -> [Note String]
   hints _ = []

-- | What an error or a warning reports, without printing it.
class ToDiagnostic a where
   toDiagnostic :: a -> Diagnostic Message

instance ToDiagnostic XastError where
   toDiagnostic :: XastError -> Diagnostic Message
   toDiagnostic (XastSemAnalyzeError e) = toDiagnostic e
   toDiagnostic (XastParseError bundle) = toDiagnostic bundle
   toDiagnostic (XastFileNotFound file dir) =
      messageOnly ("File `" <> file <> "` not found in directory: " <> dir) []

   toDiagnostic (XastModuleNotFound module_ dir) =
      messageOnly ("Module `" <> show module_ <> "` not found at path: " <> dir <> "/" <> moduleToPath module_ ".xst") []

   toDiagnostic (XastModuleNameMismatch { location = loc, expected = expected, declared = declared }) =
      let Location pos _ len = loc
          filename = sourceName pos
          report = errReport
            ("Module " <> show (blue (show declared)) <> " is declared in the file of module " <> show (blue (show expected)))
            [ (toPosition pos len filename, This ("Expected `module " <> show expected <> "`")) ]
            [ Hint ("A module is named after its path under src/: rename it to `" <> show expected <> "` or move the file to " <> moduleToPath declared ".xst") ]

      in diagnosticOf report

   toDiagnostic (XastStdNotFound directories) =
      messageOnly
         ("Std not found, looked in: " <> intercalate ", " directories)
         [ Hint "Install it with scripts/install-linux.sh or scripts\\install-windows.bat, or pass --std DIR / set XAST_STD" ]

   toDiagnostic (XastCompilerNotFound compiler) =
      messageOnly
         ("C compiler `" <> compiler <> "` not found")
         [ Hint "Pass another one with --cc, or skip the check with --no-cc" ]

   toDiagnostic (XastGeneratedCodeRejected compiler outputDirectory) =
      messageOnly
         ("`" <> compiler <> "` rejected the generated C in " <> outputDirectory <> " (see its output above)")
         [ Hint "If flecs.h is missing, pass --flecs DIR or set XAST_FLECS" ]

   toDiagnostic XastNotImplemented { feature, position } =
      messageOnly
         ("Not implemented yet: " <> feature <> positionSuffix position)
         [ Hint "This is a limit of xastc, not a mistake in the program" ]

   toDiagnostic (XastPackageCycle packages) =
      let path = intercalate " -> " (map unpack packages)
      in messageOnly ("Packages depend on each other: " <> path) []

   toDiagnostic (XastDuplicateModule module_ firstPackage secondPackage) =
      let packageNames = "`" <> unpack firstPackage <> "` and `" <> unpack secondPackage <> "`"
      in messageOnly ("Module `" <> show module_ <> "` is declared in both packages " <> packageNames) []

   toDiagnostic (XastTomlDecodeError file e) =
      messageOnly (show (yellow (file <> ": ")) <> unpack (prettyTomlDecodeError e)) []

   toDiagnostic (XastAppError details) = toDiagnostic details

   toDiagnostic XastFlecsNotFound =
      messageOnly "A program with [app] is linked with Flecs, but its directory is not known"
         [ Hint "Reinstall xastc with scripts/install-linux.sh or scripts\\install-windows.bat, which install Flecs too, or pass --flecs DIR / set XAST_FLECS" ]

   toDiagnostic (XastFlecsSourceNotFound directory) =
      messageOnly ("No flecs.c in " <> directory)
         [ Hint "The program is linked with Flecs, which is built once from flecs.c next to flecs.h" ]

   toDiagnostic (XastLinkFailed compiler program) =
      messageOnly ("`" <> compiler <> "` could not build " <> program <> " (see its output above)") []

instance ToDiagnostic AppError where
   toDiagnostic :: AppError -> Diagnostic Message
   toDiagnostic = \case
      AppUnknownPipeline system pipeline ->
         appMessage ("System " <> quoted system <> " is in pipeline " <> quoted pipeline <> ", which [app] does not declare")
            [ Hint ("Add a [[app.pipeline]] with name = \"" <> unpack pipeline <> "\", or fix the name in @Pipeline") ]

      AppNoPipeline system ->
         appMessage ("System " <> quoted system <> " is in no pipeline, so it never runs")
            [ Hint "Write @Pipeline(Name) on it, or set default-pipeline in [app]" ]

      AppUnknownDefaultPipeline pipeline ->
         appMessage ("default-pipeline " <> quoted pipeline <> " is not one of the [[app.pipeline]]") []

      AppPipelineDeclaredTwice pipeline ->
         appMessage ("Pipeline " <> quoted pipeline <> " is declared more than once") []

-- | An error of the [app] table, which has no position in the source.
appMessage :: String -> [Note Message] -> Diagnostic Message
appMessage message = messageOnly ("[app]: " <> message)

quoted :: Text -> String
quoted text = "`" <> unpack text <> "`"

moduleList :: [Module] -> String
moduleList modules = intercalate ", " (map show modules)

-- | Suggests a name with its module, e.g. @Main.Move@.
qualifiedHint :: Text -> [Module] -> [Note Message]
qualifiedHint name = \case
   module' : _ -> [ Hint ("Name it with its module, e.g. " <> quoted (pack (show module' <> ".") <> name)) ]
   []          -> []

instance ToDiagnostic (ParseErrorBundle Text Void) where
   toDiagnostic :: ParseErrorBundle Text Void -> Diagnostic Message
   toDiagnostic bundle =
      let diagnostic = errorDiagnosticFromBundle Nothing "Parsing error" Nothing bundle
          filename = sourceName . pstateSourcePos . bundlePosState $ bundle
          sourceText = unpack . pstateInput . bundlePosState $ bundle
      in addFile diagnostic filename sourceText

instance ToDiagnostic SemError where
   toDiagnostic :: SemError -> Diagnostic Message
   toDiagnostic (SEImportError details) = toDiagnostic details
   toDiagnostic (SERedeclarationError details) = toDiagnostic details
   toDiagnostic (SEModifierError details) = toDiagnostic details
   toDiagnostic (SEShadowingError details) = toDiagnostic details
   toDiagnostic (SEUndefinedError details) = toDiagnostic details
   toDiagnostic (SEDefinitionError details) = toDiagnostic details
   toDiagnostic (SETypeCheckError details) = toDiagnostic details
   toDiagnostic (SEOwnershipError details) = toDiagnostic details
   toDiagnostic (SESystemError details) = toDiagnostic details
   toDiagnostic (SENotImplemented loc feature) =
      modifierReport loc
         ("Not implemented yet: " <> feature)
         "The compiler does not support this yet"
         (Just "This is a limit of xastc, not a mistake in the program")

instance ToDiagnostic ImportError where
   toDiagnostic :: ImportError -> Diagnostic Message
   toDiagnostic (SESelfImportError module_ from to) =
      let Location fromPos _ fromLen = from
          Location toPos _ toLen = to
          filename = sourceName fromPos
          report = errReport
            ("Found self-referencing import in module: " <> highlightModule module_)
            [ (toPosition fromPos fromLen filename, Where "Module is defined here")
            , (toPosition toPos toLen filename, This "Module imports itself here")
            ]
            [Hint "A module cannot import itself. Remove this import statement."]

      in diagnosticOf report

   toDiagnostic (SECyclicImportError modules loc) =
      let Location pos _ len = loc
          filename = sourceName pos
          cycleT = show $ red $ bold $ intercalate " ─▶ " (map show modules)
          report = errReport
            ("Found cyclical import: " <> cycleT)
            [ (toPosition pos len filename, Where "Module is defined here") ]
            []

     in diagnosticOf report

   toDiagnostic (SEMissingModule module_ loc) =
      let Location pos _ len = loc
          filename = sourceName pos
          report = errReport
            ("Trying to import a missing module: " <> highlightModule module_)
            [ (toPosition pos len filename, This "Imported module does not exist") ]
            []

      in diagnosticOf report

   toDiagnostic (SEMissingImports module_ loc ids) =
      let Location pos _ len = loc
          filename = sourceName pos
          report = errReport
            ( "Imported symbols are not found in module " <> highlightModule module_ <> ": " 
               <> intercalate ", " (map show ids)
            )
            [(toPosition pos len filename, This "This import contains missing symbols")]
            []

      in diagnosticOf report

   toDiagnostic (SEPrivateImports module_ loc ids) =
      let Location pos _ len = loc
          filename = sourceName pos
          imports = intercalate ", " (map show ids)
          report = errReport
            ( "Imported symbols in module " <> highlightModule module_ <> " are private: " 
               <> imports
            )
            [(toPosition pos len filename, This "This import contains private symbols")]
            [Hint ("Add " <> imports <> " to the list of exported symbols of module " <> show (blue (bold (show module_))))]

      in diagnosticOf report

   toDiagnostic (SEInvalidExport module_ loc ids) =
      let Location pos _ len = loc
          filename = sourceName pos
          report = errReport
            ( "Invalid exported symbols in module " <> highlightModule module_ <> ": " 
               <> show (green (intercalate ", " (map show ids)))
            )
            [(toPosition pos len filename, This "This export is invalid")]
            []

      in diagnosticOf report

   toDiagnostic (SEExportedCtorAlone loc ctor typeName) =
      let Location pos _ len = loc
          filename = sourceName pos
          report = errReport
            ("Constructor " <> show (blue (show ctor)) <> " is exported without its type")
            [(toPosition pos len filename, This "Constructors are exported through their type")]
            [Hint ("Write " <> show (green (show typeName <> "(" <> show ctor <> ")")) <> ", or " <> show (green (show typeName <> "(..)")) <> " for every constructor.")]

      in diagnosticOf report

   toDiagnostic (SEInvalidExportMembers loc typeName members) =
      let Location pos _ len = loc
          filename = sourceName pos
          report = errReport
            ("Type " <> show (blue (show typeName)) <> " has no constructors or fields named: "
               <> show (green (intercalate ", " (map show members))))
            [(toPosition pos len filename, This "This export is invalid")]
            []

      in diagnosticOf report

   toDiagnostic (SEAmbiguousAlias alias locA locB) =
      let Location posA _ lenA = locA
          Location posB _ lenB = locB
          filename = sourceName posA
          report = errReport
            ("Ambiguous module import aliases found: " <> show (blue (show alias)))
            [ (toPosition posA lenA filename, Where "First module alias imported here")
            , (toPosition posB lenB filename, Where "Second module alias imported here")
            ]
            []

      in diagnosticOf report

   toDiagnostic (SEAmbiguousImport ident locA locB) =
      let Location posA _ lenA = locA
          Location posB _ lenB = locB
          filename = sourceName posA
          report = errReport
            ("Ambiguous unqualified import: " <> show (blue (show ident)))
            [ (toPosition posA lenA filename, Where "First import of this symbol")
            , (toPosition posB lenB filename, Where "Second import of this symbol")
            ]
            [ Hint "Use module qualification to disambiguate" ]

      in diagnosticOf report

   toDiagnostic (SEImportDeclConflict ident impLoc declLoc) =
      let Location posImp _ lenImp = impLoc
          Location posDecl _ lenDecl = declLoc
          filename = sourceName posImp
          report = errReport
            ("Imported name conflicts with local declaration: " <> show (blue (show ident)))
            [ (toPosition posImp lenImp filename, Where "Symbol imported here")
            , (toPosition posDecl lenDecl filename, Where "Symbol declared locally here")
            ]
            [ Hint "Rename the local declaration or use qualified imports" ]

      in diagnosticOf report

instance ToDiagnostic RedeclarationError where
   toDiagnostic :: RedeclarationError -> Diagnostic Message
   toDiagnostic (SETypeRedeclaration ident oldLoc newLoc) =
      redeclarationError "Type" ident oldLoc newLoc

   toDiagnostic (SEFnRedeclaration ident oldLoc newLoc) =
      redeclarationError "Function" ident oldLoc newLoc

   toDiagnostic (SEExternFnRedeclaration ident oldLoc newLoc) =
      redeclarationError "Extern function" ident oldLoc newLoc

   toDiagnostic (SEExternTypeRedeclaration ident oldLoc newLoc) =
      redeclarationError "Extern type" ident oldLoc newLoc

   toDiagnostic (SESystemRedeclaration ident oldLoc newLoc) =
      redeclarationError "System" ident oldLoc newLoc

   toDiagnostic (SECtorRedeclaration ident oldLoc newLoc) =
      let Location posOld _ lenOld = oldLoc
          Location posNew _ lenNew = newLoc
          filename = sourceName posNew
          report = errReport
            ("Constructor redeclared: " <> show (blue (show ident)))
            [ (toPosition posOld lenOld filename, Where "Previous declaration here")
            , (toPosition posNew lenNew filename, This "Redeclared here")
            ]
            []

      in diagnosticOf report

instance ToDiagnostic ModifierError where
   toDiagnostic :: ModifierError -> Diagnostic Message
   toDiagnostic (SEInvalidTagType loc typeName) =
      let Location pos _ len = loc
          filename = sourceName pos
          report = errReport
            ("Type " <> show (blue (show typeName)) <> " cannot be a @Tag")
            [ (toPosition pos len filename, This "Tag type must be a plain marker") ]
            [ Hint ("A tag has no type parameters and a single constructor without fields, e.g. `@Tag type " <> show typeName <> " = " <> show typeName <> ";`") ]

      in diagnosticOf report

   toDiagnostic (SETagResourceConflict loc typeName) =
      let Location pos _ len = loc
          filename = sourceName pos
          report = errReport
            ("Type " <> show (blue (show typeName)) <> " cannot be both @Tag and @Resource")
            [ (toPosition pos len filename, This "Type must be either @Tag or @Resource") ]
            [ Hint ("If you meant a resource without data, just use `@Resource type " <> show typeName <> " = " <> show typeName <> ";`") ]

      in diagnosticOf report

   toDiagnostic (SEPermanentNotResource loc typeName) =
      modifierReport loc
         ("Type " <> show (blue (show typeName)) <> " is @Permanent but not a @Resource")
         "Only a resource of the world can be permanent"
         (Just ("Write `@Resource @Permanent type " <> show typeName <> " = " <> show typeName <> ";`"))

   toDiagnostic (SEPermanentWithData loc typeName) =
      modifierReport loc
         ("Type " <> show (blue (show typeName)) <> " cannot be @Permanent, because it has data")
         "A permanent resource has no data, so nothing has to create it"
         (Just ("A permanent resource has no type parameters and a single constructor without fields, e.g. `@Resource @Permanent type " <> show typeName <> " = " <> show typeName <> ";`"))

   toDiagnostic (SEPodWithDrop loc typeName) =
      modifierReport loc
         ("Type " <> show (blue (show typeName)) <> " cannot be both @Pod and @Drop")
         "A type that frees something owns it, so a bit copy would give it two owners"
         (Just "Remove @Pod and name a copy function: @Copyable(fn)")

   toDiagnostic (SECopyableWithDrop loc typeName) =
      modifierReport loc
         ("Type " <> show (blue (show typeName)) <> " has @Drop, so @Copyable needs a copy function")
         "Copying its fields would give two owners of what it frees"
         (Just "Write @Copyable(fn), where fn : fn(T) -> T makes a real copy")

   toDiagnostic (SECopyableExtern loc typeName) =
      modifierReport loc
         ("Extern type " <> show (blue (show typeName)) <> " cannot be copied field by field")
         "Its fields are not known"
         (Just "Write @Copyable(fn) with a function that copies it, or @Pod if a bit copy is a copy")

   toDiagnostic (SEInvalidPod loc typeName problem) =
      let reason = case problem of
            PodGeneric             -> "It has type parameters"
            PodSumWithFields       -> "It has several constructors, and some have fields"
            PodNotPodField ty      -> "Field of type " <> typename ty <> " is not @Pod"
            PodZeroSizedField ty   -> "Field of type " <> typename ty <> " has no data"
      in modifierReport loc
         ("Type " <> show (blue (show typeName)) <> " cannot be @Pod")
         reason
         (Just "@Pod is for a product of numbers and other @Pod types, or an enum of constructors without fields")

   toDiagnostic (SENotCopyableField loc typeName fieldType) =
      modifierReport loc
         ("Type " <> show (blue (show typeName)) <> " cannot be @Copyable")
         ("Field of type " <> typename fieldType <> " is not copyable")
         (Just "Mark the field's type @Copyable or @Pod, or name a copy function: @Copyable(fn)")

   toDiagnostic (SEUnknownOwnershipFunction loc typeName functionName) =
      modifierReport loc
         ("Function " <> show (blue (show functionName)) <> " named by " <> show (blue (show typeName)) <> " is not declared")
         "Not found in this module"
         Nothing

   toDiagnostic (SECopyFunctionSignature loc functionName copiedType) =
      modifierReport loc
         ("Copy function " <> show (blue (show functionName)) <> " has the wrong signature")
         ("Expected fn(" <> typename copiedType <> ") -> " <> typename copiedType)
         Nothing

   toDiagnostic (SEDropFunctionSignature loc functionName droppedType) =
      modifierReport loc
         ("Drop function " <> show (blue (show functionName)) <> " has the wrong signature")
         ("Expected fn(*" <> typename droppedType <> ") -> ()")
         (Just "A drop function takes the value it destroys")

   toDiagnostic (SEUnknownIntrinsic loc name) =
      let Location pos _ len = loc
          filename = sourceName pos
          report = errReport
            ("Function " <> show (blue (show name)) <> " is not an intrinsic of the compiler")
            [ (toPosition pos len filename, This "Marked @Intrinsic here") ]
            [ Hint "Only functions the compiler defines itself can be @Intrinsic; otherwise declare it as a plain extern function" ]

      in diagnosticOf report

   toDiagnostic (SEIntrinsicOutsideStd loc name) =
      let Location pos _ len = loc
          filename = sourceName pos
          report = errReport
            ("Function " <> show (blue (show name)) <> " cannot be @Intrinsic outside Std")
            [ (toPosition pos len filename, This "Marked @Intrinsic here") ]
            [ Hint "Declare it as a plain extern function" ]

      in diagnosticOf report

   toDiagnostic (SEIntrinsicArityMismatch loc name expected actual) =
      let Location pos _ len = loc
          filename = sourceName pos
          report = errReport
            ( "Intrinsic " <> show (blue (show name)) <> " takes " <> show expected
               <> " parameter(s), but is declared with " <> show actual
            )
            [ (toPosition pos len filename, This "Declared with the wrong number of parameters") ]
            []

      in diagnosticOf report

instance ToDiagnostic ShadowingError where
   toDiagnostic :: ShadowingError -> Diagnostic Message
   toDiagnostic (SEDuplicateBinding ident oldLoc newLoc) =
      redeclarationError "Binding" ident oldLoc newLoc

   toDiagnostic (SEShadowedBinding ident outerLoc newLoc) =
      shadowingError ident outerLoc newLoc

instance ToDiagnostic UndefinedError where
   toDiagnostic :: UndefinedError -> Diagnostic Message
   toDiagnostic (SEUndefinedVar loc ident) =
      let Location pos _ len = loc
          filename = sourceName pos
          report = errReport
            ("Undefined variable: " <> show (blue (show ident)))
            [ (toPosition pos len filename, This "Not found in local/module/import scope") ]
            []

      in diagnosticOf report

   toDiagnostic (SEUndefinedCon loc ident) =
      let Location pos _ len = loc
          filename = sourceName pos
          report = errReport
            ("Undefined constructor: " <> show (blue (show ident)))
            [ (toPosition pos len filename, This "Constructor is not in scope") ]
            []

      in diagnosticOf report

   toDiagnostic (SEUndefinedType loc ident) =
      let Location pos _ len = loc
          filename = sourceName pos
          report = errReport
            ("Undefined type: " <> show (blue (show ident)))
            [ (toPosition pos len filename, This "Not declared in this module or brought in by an import") ]
            []

      in diagnosticOf report

   toDiagnostic (SEUndefinedAlias _ alias) =
      let report = errReport
            ("Undefined module alias: " <> show (blue (show alias)))
            []
            [Hint "Add `use Module as Alias` or use an existing alias"]

      in diagnosticOf report

instance ToDiagnostic OwnershipError where
   toDiagnostic :: OwnershipError -> Diagnostic Message
   toDiagnostic (SESecondNameNotCopyable loc kind cause valueType) =
      let Location pos _ len = loc
          filename = sourceName pos
          useMarker = (toPosition pos len filename, This (secondNameText kind))
          (laterMarkers, hint) = case cause of
            OldNameLive (Location laterPos _ laterLen) ->
               ( [(toPosition laterPos laterLen filename, Where "The value is needed here again")]
               , "Use the value only once, or make its type @Copyable"
               )
            NotOwned ->
               ( []
               , "The parameter is not marked `*`, so the function does not own the value. Mark it `*`, or make the type @Copyable"
               )
          report = errReport
            ("A value of type `" <> typename valueType <> "` cannot be copied here")
            (laterMarkers <> [useMarker])
            [Hint hint]

      in diagnosticOf report

   toDiagnostic (SEHandBackBroken loc function resultType problem) =
      let Location pos _ len = loc
          filename = sourceName pos
          marker = case problem of
            HandsBackFreshValue     -> "This is not the parameter, and no call hands it back"
            HandsBackOtherParameter -> "This is another parameter"
            HandsBackCopy           -> "This is a copy: the parameter is used again later"
          report = errReport
            ( maybe "A lambda" (\name -> "Function " <> show (blue (show name))) function
              <> " does not hand back its `*"
              <> typename resultType <> "` parameter"
            )
            [(toPosition pos len filename, This marker)]
            [ Hint ( "A `*" <> typename resultType <> "` result is the paired `*` parameter itself, "
                     <> "a record update of it, a value refilled from its parts, or a call that hands it back. "
                     <> "To return a new value, write the result as `" <> typename resultType <> "`" )
            ]

      in diagnosticOf report

instance ToDiagnostic SystemError where
   toDiagnostic :: SystemError -> Diagnostic Message
   toDiagnostic (SEUnmarkedResource loc resourceType) =
      modifierReport loc
         ("Type `" <> typename resourceType <> "` is not a @Resource")
         "Only a @Resource type can be taken after `with`"
         (Just ("Mark `" <> typename resourceType <> "` @Resource, or query it as a component in `#(…)`"))

   toDiagnostic (SEResourceInQuery loc componentType) =
      modifierReport loc
         ("Resource `" <> typename componentType <> "` cannot be a component of an entity")
         "A resource is the one value of its type in a world"
         (Just ("Take it as a resource after `with`: `with " <> typename componentType <> "` to read it, `with *" <> typename componentType <> "` to write it"))

   toDiagnostic (SEOnlyEntityInGroup loc) =
      modifierReport loc
         "Entity is not a term, so `#(Entity)` matches no entity"
         "Only Entity in query"
         (Just "Remove Entity from query or add other components")

   toDiagnostic (SEUnmarkedZeroSized loc componentType) =
      modifierReport loc
         ("Type `" <> typename componentType <> "` has no data")
         "A type without data needs a modifier to be queried"
         (Just "Add @Tag for a marker of entities, or @Resource for a resource")

   toDiagnostic (SEResultSlotCount loc name expected actual) =
      modifierReport loc
         ("System " <> show (blue (show name)) <> " returns " <> show actual <> " slot(s), but its signature needs " <> show expected)
         "One slot per query group, then one per `*` resource"
         (Just "Write `()` for a group that writes nothing")

   toDiagnostic (SEInvalidGroupSlot loc name group problem) =
      let slotName = "The slot of query group " <> show group <> " of system " <> show (blue (show name))
          (message, marker) = case problem of
            NotInGroup ty    -> (slotName <> " writes `" <> typename ty <> "`, which the group does not query", "A group writes only its own components")
            WrittenTwice ty  -> (slotName <> " writes `" <> typename ty <> "` twice", "Each component is written once")
            WrittenMarker ty -> (slotName <> " writes `" <> typename ty <> "`, which has no data", "A tag is only queried, never written")
            WrittenEntity    -> (slotName <> " writes `Entity`, which is read only", "Entity is only queried, never written")
      in modifierReport loc message marker
            (Just "A slot is `()`, one component of the group, or a tuple of its components")

   toDiagnostic (SEInvalidResourceSlot loc name resourceType slotType) =
      modifierReport loc
         ("The slot of `*" <> typename resourceType <> "` in system " <> show (blue (show name)) <> " is `" <> typename slotType <> "`")
         "The slot of a `*` resource hands it back"
         (Just ("Write `" <> typename resourceType <> "` for this slot, or `Option " <> typename resourceType <> "` to remove it with `None`"))

   toDiagnostic (SEOptionalPermanent loc name resourceType) =
      modifierReport loc
         ("System " <> show (blue (show name)) <> " returns `Option " <> typename resourceType <> "`, but `" <> typename resourceType <> "` is @Permanent")
         "A @Permanent resource always exists: it is never removed or created"
         (Just ("Write `" <> typename resourceType <> "` for this slot"))

   toDiagnostic (SEInvalidBundle loc bundleType problem) =
      let given = "`" <> typename bundleType <> "` is not a bundle of components"
          (message, marker, hint) = case problem of
            RepeatedInBundle ty -> (given <> ": `" <> typename ty <> "` is in it twice", "Each component is given once", "Remove one of them")
            ResourceInBundle ty -> (given <> ": `" <> typename ty <> "` is a resource", "A resource is the one value of its type in a world", "Create it in the result of a system instead")
            UnmarkedInBundle ty -> (given <> ": `" <> typename ty <> "` has no data", "A type without data is a component only as a tag", "Add @Tag to `" <> typename ty <> "`")
            NotAComponent ty    -> (given <> ": `" <> typename ty <> "` is not a component", "A component is a declared type", "Wrap it in a type of your own, e.g. `type Score = Score Int;`")
      in modifierReport loc message marker (Just hint)

   toDiagnostic (SERemovalWithGroup loc name resourceType) =
      modifierReport loc
         ("System " <> show (blue (show name)) <> " removes `" <> typename resourceType <> "`, but it runs over entities")
         "The entities after `None` would still use the removed resource"
         (Just ("Create a resource without data as a mark, and remove `" <> typename resourceType <> "` in a system without a query"))

instance ToDiagnostic DefinitionError where
   toDiagnostic :: DefinitionError -> Diagnostic Message
   toDiagnostic (SEIntrinsicTypeOutsideStd loc kind) =
      let Location pos _ len = loc
          filename = sourceName pos
          report = errReport
            ("`" <> typename (TyInt kind) <> "` can only be used in Std")
            [ (toPosition pos len filename, This "Used here") ]
            [ Hint "Use a concrete type, e.g. `Int`, or a generic" ]

      in diagnosticOf report

   toDiagnostic (SEHandedBackWithoutTake loc resultType) =
      let Location pos _ len = loc
          filename = sourceName pos
          report = errReport
            ("Result `*" <> typename resultType <> "` hands back nothing")
            [ (toPosition pos len filename, This "There is no `*` parameter of this type") ]
            [ Hint ("A `*` result returns a `*` parameter to the caller. Take one with `*" <> typename resultType <> "`, or return a new value: `" <> typename resultType <> "`") ]

      in diagnosticOf report

   toDiagnostic (SEMissingFnDef loc ident) =
      let Location pos _ len = loc
          filename = sourceName pos
          report = errReport
            ("Function `" <> show ident <> "` is implemented but never declared")
            [(toPosition pos len filename, This "No matching function declaration found")]
            [Hint "Add a function declaration for this implementation"]

      in diagnosticOf report

   toDiagnostic (SEExtraFnDef loc ident others) =
      let Location pos _ len = loc
          filename = sourceName pos
          report = errReport
            ("Function `" <> show ident <> "` has multiple implementations")
            ( (toPosition pos len filename, This "Redundant implementation here")
            : [ (toPosition p l filename, Where "Also implemented here") | Location p _ l <- others ]
            )
            []

      in diagnosticOf report

   toDiagnostic (SEMissingFnImpls loc ident) =
      let Location pos _ len = loc
          filename = sourceName pos
          report = errReport
            ("Function `" <> show ident <> "` is declared but never implemented")
            [(toPosition pos len filename, This "Declared here but never implemented")]
            [Hint "Add an implementation for this function"]

      in diagnosticOf report

   toDiagnostic (SEMissingSystemDef loc ident) =
      let Location pos _ len = loc
          filename = sourceName pos
          report = errReport
            ("System `" <> show ident <> "` is implemented but never declared")
            [(toPosition pos len filename, This "No matching system declaration found")]
            [Hint "Add a system declaration for this implementation"]

      in diagnosticOf report

   toDiagnostic (SEExtraSystemDef loc ident others) =
      let Location pos _ len = loc
          filename = sourceName pos
          report = errReport
            ("System `" <> show ident <> "` has multiple implementations")
            ( (toPosition pos len filename, This "Redundant implementation here")
            : [ (toPosition p l filename, Where "Also implemented here") | Location p _ l <- others ]
            )
            []

      in diagnosticOf report

   toDiagnostic (SEMissingSystemImpls loc ident) =
      let Location pos _ len = loc
          filename = sourceName pos
          report = errReport
            ("System `" <> show ident <> "` is declared but never implemented")
            [(toPosition pos len filename, This "Declared here but never implemented")]
            [Hint "Add an implementation for this system"]

      in diagnosticOf report

instance ToDiagnostic TypeCheckError where
   toDiagnostic :: TypeCheckError -> Diagnostic Message
   toDiagnostic (SEIntegerOutOfBounds loc kind value (low, high)) =
      let Location pos _ len = loc
          filename = sourceName pos
          report = errReport
            ( "`" <> show kind <> "` integer literal value `" <> show value <> "` is out of bounds " )
            [ ( toPosition pos len filename
             , This 
               ( "This value is of type `" <> show kind <> "` and its bounds are "
               <> show low <> ".." <> show high
               )
              )
            ]
            []

      in diagnosticOf report

   toDiagnostic (SETypeError loc expected actual) =
      let Location pos _ len = loc
          filename = sourceName pos
          report = errReport
            ( "Type mismatch: expected `" <> show (green (typename expected))
               <> "`, but got `" <> show (red (typename actual)) <> "`"
            )
            [(toPosition pos len filename, This "This expression has the wrong type")]
            []

      in diagnosticOf report

   toDiagnostic (SEListElementTypeMismatch locA tyA locB tyB) =
      let Location posA _ lenA = locA
          Location posB _ lenB = locB
          filename = sourceName posA
          report = errReport
            "List elements have mismatched types"
            [ (toPosition posA lenA filename, Where ("Previous element has type `" <> typename tyA <> "`"))
            , (toPosition posB lenB filename, This ("This element has type `" <> typename tyB <> "`, expected `" <> typename tyA <> "`"))
            ]
            []

      in diagnosticOf report

   toDiagnostic (SEThenElseTypeMismatch locThen tyThen locElse tyElse) =
      let Location posThen _ lenThen = locThen
          Location posElse _ lenElse = locElse
          filename = sourceName posThen
          report = errReport
            "The branches of this `if` have different types"
            [ (toPosition posThen lenThen filename, Where ("The `then` branch has type `" <> typename tyThen <> "`"))
            , (toPosition posElse lenElse filename, This ("The `else` branch has type `" <> typename tyElse <> "`, expected `" <> typename tyThen <> "`"))
            ]
            []

      in diagnosticOf report

   toDiagnostic (SEInfiniteType loc tyVar ty) =
      let Location pos _ len = loc
          filename = sourceName pos
          report = errReport
            ( "Cannot construct infinite type: t" <> show tyVar <> " ~ " <> typename ty )
            [(toPosition pos len filename, This "Infinite type detected here")]
            [Hint "Check for a self-referencing definition"]

      in diagnosticOf report

   toDiagnostic (SEUnsatisfiedConstraint loc constraint origin actual) =
      let Location pos _ len = loc
          Location originPos _ originLen = origin
          filename = sourceName pos
          valueMarker = (toPosition pos len filename, This ("This has type `" <> typename actual <> "`"))
          originMarker = (toPosition originPos originLen filename, Where ("`" <> typename (TyInt constraint) <> "` is required here"))
          markers = if origin == loc then [valueMarker] else [valueMarker, originMarker]
          report = errReport
            ("Type `" <> show (red (typename actual)) <> "` is not " <> constraintDescription constraint)
            markers
            [Note (constraintTypesNote constraint)]

      in diagnosticOf report

   toDiagnostic (SEAmbiguousConstraint loc constraint) =
      let Location pos _ len = loc
          filename = sourceName pos
          report = errReport
            ("Cannot tell which " <> typename (TyInt constraint) <> " type is meant here")
            [(toPosition pos len filename, This "The type of this expression is never fixed")]
            [Hint "Use the value with a concrete type, e.g. pass it to a function taking `Int`"]

      in diagnosticOf report

   toDiagnostic (SETooManyArgs loc ty) =
      let Location pos _ len = loc
          filename = sourceName pos
          report = errReport
            ("A function of type `" <> typename ty <> "` takes no parameters")
            [(toPosition pos len filename, This "Called with an argument here")]
            [Hint "Call it with `()`"]

      in diagnosticOf report

   toDiagnostic (SENotAFunction loc ty) =
      let Location pos _ len = loc
          filename = sourceName pos
          report = errReport
            ("Cannot apply arguments to a non-function value of type `" <> typename ty <> "`")
            [(toPosition pos len filename, This "This value is not a function")]
            []

      in diagnosticOf report

   toDiagnostic (SECtorArityMismatch loc ident expected actual) =
      let Location pos _ len = loc
          filename = sourceName pos
          report = errReport
            ( "Constructor `" <> show ident <> "` expects " <> show expected
               <> " argument(s), but got " <> show actual
            )
            [(toPosition pos len filename, This "Called with the wrong number of arguments")]
            []

      in diagnosticOf report

   toDiagnostic (SEFnArityMismatch loc ident expected actual) =
      let Location pos _ len = loc
          filename = sourceName pos
          report = errReport
            ( "Function `" <> show ident <> "` expects " <> show expected
               <> " argument(s), but got " <> show actual
            )
            [ (toPosition pos len filename, This "Called/implemented with the wrong number of arguments") ]
            []

      in diagnosticOf report

   toDiagnostic (SESystemArityMismatch loc ident expected actual) =
      let Location pos _ len = loc
          filename = sourceName pos
          report = errReport
            ( "System `" <> show ident <> "` expects " <> show expected
               <> " pattern(s) here, but got " <> show actual
            )
            [ (toPosition pos len filename, This "Wrong number of patterns") ]
            []

      in diagnosticOf report

   toDiagnostic (SEUnknownField loc con fld) =
      let Location pos _ len = loc
          filename = sourceName pos
          report = errReport
            ("Constructor " <> show (blue (show con)) <> " has no field: " <> show (blue (show fld)))
            [ (toPosition pos len filename, This "Unknown field") ]
            []

      in diagnosticOf report

   toDiagnostic (SEMissingFields loc con fields) =
      let Location pos _ len = loc
          filename = sourceName pos
          fieldsList = intercalate ", " (map show fields)
          report = errReport
            ("Constructor " <> show (blue (show con)) <> " is built without its fields: " <> fieldsList)
            [ (toPosition pos len filename, This "Missing fields") ]
            [ Hint "Every field of a record must be given when it is built; to change a few fields of an existing record, use an update: `record { field = value }`" ]

      in diagnosticOf report

   toDiagnostic (SEDuplicateField loc con fld) =
      let Location pos _ len = loc
          filename = sourceName pos
          report = errReport
            ("Field " <> show (blue (show fld)) <> " of " <> show (blue (show con)) <> " is given more than once")
            [ (toPosition pos len filename, This "Repeated field") ]
            []

      in diagnosticOf report

   toDiagnostic (SEHiddenField loc typeName fld) =
      let Location pos _ len = loc
          filename = sourceName pos
          moduleText = maybe "its module" show typeName.moduleName
          report = errReport
            ("Field " <> show (blue (show fld)) <> " of " <> show (blue (show typeName.name)) <> " is not exported by " <> moduleText)
            [ (toPosition pos len filename, This "Hidden field") ]
            [ Hint ("Use the functions of " <> moduleText <> ", or export the field there: " <> show typeName.name <> "(" <> show fld <> ")") ]

      in diagnosticOf report

   toDiagnostic (SEHiddenPositionalField loc typeName index) =
      let Location pos _ len = loc
          filename = sourceName pos
          moduleText = maybe "its module" show typeName.moduleName
          report = errReport
            ("Field " <> show (blue ("." <> show index)) <> " of " <> show (blue (show typeName.name)) <> " is not accessible: its constructor is not exported by " <> moduleText)
            [ (toPosition pos len filename, This "Hidden constructor") ]
            [ Hint ("Make the constructor public: add " <> show typeName.name <> "(..) to `exports { ... }` of " <> moduleText) ]

      in diagnosticOf report

   toDiagnostic (SENotARecordType loc ty) =
      let Location pos _ len = loc
          filename = sourceName pos
          report = errReport
            ("Cannot access fields on non-record type: " <> show ty)
            [ (toPosition pos len filename, This "Not a record type") ]
            []

      in diagnosticOf report

   toDiagnostic (SENotATupleType loc ty) =
      let Location pos _ len = loc
          filename = sourceName pos
          report = errReport
            ("Cannot access indices on non-tuple type: " <> show ty)
            [ (toPosition pos len filename, This "Not a tuple type") ]
            []

      in diagnosticOf report

   toDiagnostic (SEAmbiguousFieldAccess RecordField loc conIdent otherCtors) =
      let Location pos _ len = loc
          filename = sourceName pos
          othersList = intercalate ", " (map show otherCtors)
          report = errReport
            ("Cannot access/update fields of " <> show (blue (show conIdent)) <> ": its type has other constructors too (" <> othersList <> ")")
            [ (toPosition pos len filename, This "Ambiguous field access on a multi-constructor type") ]
            [ Hint "Field getters and record update syntax only work when the record variant is the only constructor of its type. Pattern-match instead to pick out the fields for this variant." ]

      in diagnosticOf report

   toDiagnostic (SEAmbiguousFieldAccess TupleField loc conIdent otherCtors) =
      let Location pos _ len = loc
          filename = sourceName pos
          othersList = intercalate ", " (map show otherCtors)
          report = errReport
            ("Cannot access indices of " <> show (blue (show conIdent)) <> ": its type has other constructors too (" <> othersList <> ")")
            [ (toPosition pos len filename, This "Ambiguous tuple index access on a multi-constructor type") ]
            [ Hint "Field index getters syntax only work when the tuple variant is the only constructor of its type. Pattern-match instead to pick out the fields for this variant." ]

      in diagnosticOf report

   toDiagnostic (SEInvalidTupleIndex loc ty idx) =
      let Location pos _ len = loc
          filename = sourceName pos
          report = errReport
            ("Invalid tuple index " <> show idx <> " on type: " <> show ty)
            [ (toPosition pos len filename, This "Invalid tuple index") ]
            []

      in diagnosticOf report

   toDiagnostic (SENonExhaustiveMatch loc missingCases) =
      let Location pos _ len = loc
          filename = sourceName pos
          missingList = intercalate ", " (map (show . blue . unpack) missingCases)
          report = errReport
            ("Non-exhaustive match: not covered " <> missingList)
            [ (toPosition pos len filename, This "Some values match no arm here") ]
            [ Hint "Add arms for the missing cases or a wildcard/variable arm. A @NonExhaustive type always needs a wildcard arm." ]

      in diagnosticOf report

   toDiagnostic (SEDoubtfulPattern loc missingCases) =
      let Location pos _ len = loc
          filename = sourceName pos
          missingList = intercalate ", " (map (show . blue . unpack) missingCases)
          report = errReport
            ("Doubtful pattern: not covered " <> missingList)
            [ (toPosition pos len filename, This "Some values do not match this pattern") ]
            [ Hint "A `let` or lambda parameter pattern must match every value. Use `match` to handle the other cases." ]

      in diagnosticOf report

-- | A report for a type or function whose modifiers do not fit it.
modifierReport :: Location -> String -> String -> Maybe String -> Diagnostic Message
modifierReport loc message marker hint =
   let Location pos _ len = loc
       filename = sourceName pos
       report = errReport
         message
         [ (toPosition pos len filename, This marker) ]
         [ Hint text | Just text <- [hint] ]
   in diagnosticOf report

redeclarationError :: String -> Ident -> Location -> Location -> Diagnostic Message
redeclarationError kind ident oldLoc newLoc =
   let Location posOld _ lenOld = oldLoc
       Location posNew _ lenNew = newLoc
       filename = sourceName posNew
       report = errReport
         (kind <> " redeclared: " <> show (blue (show ident)))
         [ (toPosition posOld lenOld filename, Where "Previous declaration here")
         , (toPosition posNew lenNew filename, This "Redeclared here")
         ]
         []

   in diagnosticOf report

shadowingError :: Ident -> Location -> Location -> Diagnostic Message
shadowingError ident outerLoc newLoc =
   let Location posOld _ lenOld = outerLoc
       Location posNew _ lenNew = newLoc
       filename = sourceName posNew
       report = errReport
         ("Shadowing is not allowed: " <> show (blue (show ident)))
         [ (toPosition posOld lenOld filename, Where "Already bound here")
         , (toPosition posNew lenNew filename, This "Cannot shadow it here")
         ]
         []

   in diagnosticOf report

-- | Gives out the warnings of one phase of the analysis.
printWarnings :: Messages -> [SemWarning] -> IO ()
printWarnings messages warns = emit messages (foldMap warningDiagnostic warns)

warningDiagnostic :: SemWarning -> Diagnostic Message
warningDiagnostic (SWRedundantImport intr) = case intr of
   InterModule (Located (Location pos _ len) module_) ->
      let filename = sourceName pos
          report = warnReport
            ("Redundant module import: " <> highlightModule module_)
            [ (toPosition pos len filename, Where "Module is imported here")
            ]
            []

      in diagnosticOf report

   InterSelect _ [] -> mempty

   InterSelect module_ xs ->
      let dat = L.forEach xs $
            \(Located loc ident) ->
               let Location pos _ len = loc
                   fname = sourceName pos
               in (ident, (toPosition pos len fname, Blank))
          report =
            Warn
            Nothing
            ( "Redundant imports in module " <> highlightModule module_ <> ": "
               <> intercalate ", " (map (show . fst) dat)
            )
            (map snd dat)
            [ Hint $ "Remove redundant imports: "
               <> mark q
               <> intercalate (mark q <> ", " <> mark q) (map (mark . show . fst) dat)
               <> mark q
            ]
            where
               mark = show . yellow
               q = "\""

      in diagnosticOf report

warningDiagnostic (SWFunctionGayness (Location pos _ len) ident args ) =
   let filename = sourceName pos
       report = warnReport
         ("Function `" <> show ident <> "` is too gay")
         [ (toPosition pos len filename, Where $ "This function has " <> show args <> " parameters")
         ]
         [ Hint "Consider reducing its gayness"]

   in diagnosticOf report

warningDiagnostic (SWUnreachableClause (Location pos _ len)) =
   let filename = sourceName pos
       report = warnReport
         "Unreachable pattern"
         [ (toPosition pos len filename, This "No value gets here") ]
         [ Hint "The patterns before it match every value it does. Remove it, or move it up." ]

   in diagnosticOf report

warningDiagnostic (SWMisplacedPrime (Location pos _ len) ident) =
   let filename = sourceName pos
       report = warnReport
         ("Function `" <> show ident <> "` has `'` inside its name")
         [ (toPosition pos len filename, This "`'` is not the last character here") ]
         [ Hint "A single `'` at the end marks the unique variant of a function, e.g. `map'` for `map`." ]

   in diagnosticOf report

warningDiagnostic (SWUnusedImport module_) =
   diagnosticOf (warnReport ("Unused import: " <> highlightModule module_) [] [])

warningDiagnostic (SWDeadCode ident) =
   diagnosticOf (warnReport ("Unused declaration: " <> show (blue (show ident))) [] [])

highlightModule :: Module -> String
highlightModule = show . blue . show

-- | E.g. "a number type".
constraintDescription :: TyIntrinsic -> String
constraintDescription TyNumber = "a number type"
constraintDescription TyConcat = "a concatenative type"
constraintDescription TyBundle = "a component bundle type"

-- | The types that satisfy the constraint.
constraintTypesNote :: TyIntrinsic -> String
constraintTypesNote TyNumber =
   let names = map quotedName numberTypeNames
   in "Number types are " <> intercalate ", " names
constraintTypesNote TyConcat =
   "Concatenative types are " <> quotedName stringTypeName <> " and " <> quotedName listTypeName
constraintTypesNote TyBundle = 
   "Bundle types are: a declared component, a @Tag, or a flat tuple of them, each written once"

-- | A name as it is written in messages, e.g. @`Int`@.
quotedName :: Ident -> String
quotedName name = "`" <> show name <> "`"

-- | An error without a source location, e.g. a missing package.
-- | The place of a program in a message, e.g. @ (at Main.xst:4:10)@; nothing if it is unknown.
positionSuffix :: Maybe SourcePos -> String
positionSuffix = \case
   Just place -> " (at " <> sourcePosPretty place <> ")"
   Nothing    -> ""

-- | The text of a message, with its colors in it.
type Message = String

-- | An error that points at no place in a source file.
messageOnly :: Message -> [Note Message] -> Diagnostic Message
messageOnly message notes = diagnosticOf (Err Nothing message [] notes)

errReport :: Message -> [(Position, Marker Message)] -> [Note Message] -> Report Message
errReport = Err Nothing

warnReport :: Message -> [(Position, Marker Message)] -> [Note Message] -> Report Message
warnReport = Warn Nothing

-- | A diagnostic of one report, without the source files it points into.
diagnosticOf :: Report Message -> Diagnostic Message
diagnosticOf = addReport mempty

-- | How errors and warnings are printed: @--message-format@.
data MessageFormat
   = TextMessages  -- ^ for a person, with the source lines and colors, as they come
   | JsonMessages  -- ^ for a program such as an editor, one JSON object when the command ends
   deriving (Eq, Show)

-- | How a command ended.
data Status = Succeeded | Failed

-- | Where the errors and warnings of one command go.
data Messages = Messages
   { format    :: MessageFormat
   , collected :: IORef (Diagnostic Message)  -- ^ for JSON: everything so far
   }

newMessages :: MessageFormat -> IO Messages
newMessages format = Messages format <$> newIORef mempty

-- | Prints the reports at once as text, or keeps them for the JSON at the end.
emit :: Messages -> Diagnostic Message -> IO ()
emit messages diagnostic = when (hasReports diagnostic) $ case messages.format of
   TextMessages -> printWithSources diagnostic
   JsonMessages -> modifyIORef' messages.collected (<> diagnostic)

-- | Prints the JSON of the command with every report it gave; text was printed already.
finish :: Messages -> Status -> IO ()
finish messages status = case messages.format of
   TextMessages -> pure ()
   JsonMessages -> do
      diagnostic <- readIORef messages.collected
      LazyBytes.putStrLn (resultJson status diagnostic)

-- | Prints the reports with the source files they point into, each file read once.
printWithSources :: Diagnostic Message -> IO ()
printWithSources diagnostic = do
   let paths = L.dedup (sourceFilesOf diagnostic)
   contents <- mapM readFile paths
   let addSource withFiles (path, content) = addFile withFiles path content
   let withFiles = foldl addSource diagnostic (zip paths contents)
   printDiagnostic stdout WithUnicode (TabSize 4) defaultStyle withFiles

-- | One line of JSON, e.g. @{"status":"error","reports":[...]}@.
--   The reports are without colors and without the text of the source files.
resultJson :: Status -> Diagnostic Message -> LazyBytes.ByteString
resultJson status diagnostic =
   let statusName = case status of
         Succeeded -> "success" :: String
         Failed    -> "error"
       reports = reportsOf (fmap withoutColors diagnostic)
   in encode (object [Key.fromString "status" .= statusName, Key.fromString "reports" .= reports])

-- | The files that the markers of the reports point into.
sourceFilesOf :: Diagnostic msg -> [FilePath]
sourceFilesOf diagnostic =
   [ path | report <- reportsOf diagnostic, (Position _ _ path, _) <- markersOf report ]

markersOf :: Report msg -> [(Position, Marker msg)]
markersOf = \case
   Err _ _ markers _  -> markers
   Warn _ _ markers _ -> markers

toPosition :: SourcePos -> Int -> FilePath -> Position
toPosition (SourcePos _ line col) len filename =
   let startLine = unPos line
       startCol = unPos col
       endLine = startLine
       endCol = startCol + len
   in Position (startLine, startCol) (endLine, endCol) filename

secondNameText :: SecondNameKind -> String
secondNameText = \case
   Rebound       -> "It is bound to a second name here"
   Returned      -> "It is returned here"
   Stored        -> "It is stored in another value here"
   Captured      -> "A lambda captures it here"
   PassedToTake  -> "It is passed to a `*` parameter here"
   FieldHandedOn -> "This field is handed on here"
