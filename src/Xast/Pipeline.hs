{-# LANGUAGE LambdaCase #-}
module Xast.Pipeline where

import qualified Data.Map as M
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL

import Control.Applicative ((<|>))
import Control.Exception (IOException, handle, try)
import Control.Monad (filterM, forM_, unless, when)
import Control.Monad.Except
import Control.Monad.IO.Class (MonadIO (liftIO))

import Data.Maybe (fromMaybe, isJust, listToMaybe, maybeToList)

import System.Directory (XdgDirectory (XdgData), canonicalizePath, createDirectoryIfMissing, doesFileExist, getModificationTime, getXdgDirectory, makeAbsolute)
import System.Environment (getExecutablePath, lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>), takeDirectory)
import System.IO
import System.Info (os)
import System.Process

import Text.Pretty.Simple (pShowNoColor)

import Xast.AST
import Xast.App (App, AppScope (..), declaredSystems, resolveApp)
import Xast.Codegen.C.Pass (codegen, mainFilename)
import Xast.Codegen.C.Pretty (debugPrograms, prettyProgram)
import Xast.Codegen.C.Types (CProgram (..))
import Xast.Config (ProjectConfig (..), XastConfig (..))
import Xast.Error.Pretty (Messages (..), MessageFormat (..), Status (..), ToDiagnostic (toDiagnostic), emit, finish, newMessages, printWarnings)
import Xast.Error.Types (XastError (..))
import Xast.Lowerer.EraseZero (eraseZeroSized, eraseIntrinsic, EraseResult (..))
import Xast.Lowerer.Pass (lowerPrograms)
import Xast.Lowerer.Types (Kira (..), KirIntrinsicDef)
import Xast.Package (Package (..), loadPackage, loadPackages, modulePackages, parsePackage, preludeImport)
import Xast.SemAnalyzer.Pass (fullAnalysis)
import Xast.SemAnalyzer.Types (AnalysisResult (..))
import Xast.Utils.Compiler (Target (Target64))
import Xast.Utils.Generic (NotImplemented (..))
import Xast.Utils.Pretty

-- | What every command needs to find a project.
data ProjectOptions = ProjectOptions
   { directory     :: FilePath        -- ^ the project, e.g. @examples/Shapes@
   , stdDirectory  :: Maybe FilePath  -- ^ @--std@
   , messageFormat :: MessageFormat   -- ^ @--message-format@
   }

data BuildOptions = BuildOptions
   { project         :: ProjectOptions
   , outputDirectory :: Maybe FilePath  -- ^ @-o@, otherwise @<project>/build@
   , compiler        :: Maybe String    -- ^ checks the generated C; @Nothing@ for @--no-cc@
   , flecsDirectory  :: Maybe FilePath  -- ^ @--flecs@, otherwise @XAST_FLECS@
   , mode            :: BuildMode       -- ^ @--release@, otherwise a debug build
   }

-- | How the program is compiled.
data BuildMode
   = Debug    -- ^ the checks stay, and a debugger sees the code
   | Release  -- ^ optimized, without the checks
   deriving (Eq, Show)

-- | @xastc flecs@: where Flecs is and what compiles it.
data FlecsOptions = FlecsOptions
   { compiler       :: String          -- ^ @--cc@
   , flecsDirectory :: Maybe FilePath  -- ^ @--flecs@, otherwise @XAST_FLECS@, otherwise the installed one
   }

-- | A stage of the compiler to print.
data DumpStage
   = DumpParsed     -- ^ the syntax tree of every module
   | DumpDesugared  -- ^ after semantic analysis
   | DumpKira       -- ^ the intermediate representation, after erasure
   | DumpC          -- ^ the generated C

data DumpOptions = DumpOptions
   { stage   :: DumpStage
   , project :: ProjectOptions
   , module' :: Maybe Module  -- ^ @--module@: print only this one
   }

-- #### COMMANDS ####

-- | @xastc check@: parses and analyzes the project.
runCheck :: ProjectOptions -> IO ExitCode
runCheck options = report options.messageFormat "Check" $ \messages -> do
   analysis <- analyzeProject messages options
   return analysis.warningsCount

-- | @xastc build@: writes the generated C and checks it with a C compiler.
--   A project with @[app]@ is also linked into a program.
runBuild :: BuildOptions -> IO ExitCode
runBuild options = report options.project.messageFormat "Compilation" $ \messages -> do
   analysis <- analyzeProject messages options.project
   project <- loadPackage options.project.directory
   generated <- liftEither (generateProject project analysis)
   let outputDirectory = buildDirectory options
   liftIO $ writePrograms outputDirectory generated.programs
   forM_ options.compiler $ \compiler -> do
      checkGeneratedCode compiler options.flecsDirectory outputDirectory generated.programs
      when (isJust project.config.appConfig) $
         linkProgram compiler options.mode options.flecsDirectory outputDirectory (programName project)
   return analysis.warningsCount

-- | @xastc run@: builds the program of @[app]@ and runs it.
runRun :: BuildOptions -> IO ExitCode
runRun options = runBuild options >>= \case
   ExitSuccess -> runExceptT (loadPackage options.project.directory) >>= \case
      Right project -> do
         program <- makeAbsolute (buildDirectory options </> programName project)
         hFlush stdout
         rawSystem program []
      Left _ -> pure (ExitFailure 1)
   failure -> pure failure

-- | @xastc flecs@: compiles Flecs next to its @flecs.c@ for both modes, so
--   that programs are linked with it without compiling it. The install scripts run it.
runFlecs :: FlecsOptions -> IO ExitCode
runFlecs options = report TextMessages "Flecs" $ \_ -> do
   (flecsDirectory, flecsSource) <- locateFlecs options.flecsDirectory
   forM_ [Debug, Release] $ \mode ->
      compileFlecs options.compiler mode flecsSource (flecsDirectory </> flecsObjectName mode)
   return 0

-- | @-o@, otherwise @<project>/build@.
buildDirectory :: BuildOptions -> FilePath
buildDirectory options = fromMaybe (options.project.directory </> "build") options.outputDirectory

-- | The program is named after the project, e.g. @build/hello@.
programName :: Package -> FilePath
programName project = T.unpack project.config.projectConfig.name

-- | @xastc dump@: prints one stage of the compiler.
runDump :: DumpOptions -> IO ExitCode
runDump options = report options.project.messageFormat "Dump" $ \messages -> case options.stage of
   DumpParsed -> do
      loaded <- loadProject options.project
      liftIO $ dumpModules options.module' (.moduleDef.name) loaded.programs
      return 0
   DumpDesugared -> do
      analysis <- analyzeProject messages options.project
      liftIO $ dumpModules options.module' (.moduleDef.name) analysis.progs
      return analysis.warningsCount
   DumpKira -> do
      analysis <- analyzeProject messages options.project
      liftIO $ dumpModules options.module' (.moduleName) (generate analysis).kira
      return analysis.warningsCount
   DumpC -> do
      analysis <- analyzeProject messages options.project
      let programs = (generate analysis).programs
      liftIO $ putStrLn $ debugPrograms (selectPrograms options.module' programs)
      return analysis.warningsCount

-- #### STAGES ####

-- | The project and its dependencies, Std included, parsed.
data LoadedProject = LoadedProject
   { packageOfModule :: M.Map Module PackageName
   , programs        :: [Program Parsed]
   }

loadProject :: ProjectOptions -> ExceptT [XastError] IO LoadedProject
loadProject options = do
   packages <- loadPackages options.stdDirectory options.directory
   packageOfModule <- liftEither (modulePackages packages)
   programs <- concat <$> mapM parsePackage packages
   return LoadedProject
      { packageOfModule = packageOfModule
      , programs        = map (withPrelude packageOfModule) programs
      }

analyzeProject :: Messages -> ProjectOptions -> ExceptT [XastError] IO AnalysisResult
analyzeProject messages options = do
   loaded <- loadProject options
   -- FIXME: Target64 only
   let analysis = fullAnalysis (printWarnings messages) ignoreSavedFile loaded.programs loaded.packageOfModule Target64
   result <- liftIO (runExceptT analysis)
   case result of
      Left errors    -> throwError (map XastSemAnalyzeError errors)
      Right analyzed -> pure analyzed

-- | The analysis may save files; nothing uses that yet.
ignoreSavedFile :: FilePath -> String -> IO ()
ignoreSavedFile _ _ = pure ()

-- | What the backend produces from an analyzed project.
data Generated = Generated
   { kira     :: [Kira]
   , programs :: [CProgram]
   }

-- | The program as the backend gets it: lowered, without zero-sized values.
data Lowered = Lowered
   { erased     :: EraseResult
   , intrinsics :: [KirIntrinsicDef]
   }

lowered :: AnalysisResult -> Lowered
lowered analysis =
   let (lowerings, typeDefs, intrinsicDefs) = lowerPrograms analysis
   in Lowered
      { erased     = eraseZeroSized lowerings typeDefs
      , intrinsics = map (eraseIntrinsic typeDefs) intrinsicDefs
      }

-- | The code of a library, without @main@.
generate :: AnalysisResult -> Generated
generate analysis = generateFrom (lowered analysis) Nothing

-- | The code of the project, with @main@ when it has @[app]@.
generateProject :: Package -> AnalysisResult -> Either [XastError] Generated
generateProject project analysis =
   let program = lowered analysis
   in case project.config.appConfig of
      Nothing     -> Right (generateFrom program Nothing)
      Just config -> case resolveApp (appScope project analysis) config of
         Left errors -> Left (map XastAppError errors)
         Right app   -> Right (generateFrom program (Just app))

-- | What @[app]@ may name: the systems of the project's modules.
appScope :: Package -> AnalysisResult -> AppScope
appScope project analysis =
   let modules = project.config.projectConfig.modules
   in AppScope { systems = declaredSystems modules analysis.progs }

generateFrom :: Lowered -> Maybe App -> Generated
generateFrom program app =
   let erased = program.erased
       programs = codegen erased.programs erased.types erased.ecsTags erased.resources program.intrinsics app
   in Generated { kira = erased.programs, programs = programs }

-- | Every module outside Std implicitly imports Std.Prelude.
withPrelude :: M.Map Module PackageName -> Program Parsed -> Program Parsed
withPrelude packageOfModule program =
   let inStd = M.lookup program.moduleDef.name packageOfModule == Just stdPackageName
   in if inStd then 
      program
   else 
      program { imports = preludeImport program : program.imports }

-- #### OUTPUT ####

-- | Writes each program to its path under the output directory,
--   e.g. @build/src/Main.h@.
writePrograms :: FilePath -> [CProgram] -> IO ()
writePrograms outputDirectory programs = forM_ programs $ \program -> do
   let file = outputDirectory </> program.path
   createDirectoryIfMissing True (takeDirectory file)
   writeFile file (show (prettyProgram program))

-- | Compiles a file including every generated header, without linking,
--   e.g. @gcc -fsyntax-only -x c -I build -@.
checkGeneratedCode
   :: String          -- ^ the C compiler, e.g. @gcc@
   -> Maybe FilePath  -- ^ @--flecs@
   -> FilePath        -- ^ the output directory
   -> [CProgram]
   -> ExceptT [XastError] IO ()
checkGeneratedCode compiler flecsOption outputDirectory programs = do
   flecsDirectory <- liftIO (findFlecs flecsOption)
   includeDirectories <- liftIO $ mapM makeAbsolute (outputDirectory : maybeToList flecsDirectory)
   let arguments = ["-fsyntax-only", "-x", "c"] ++ map ("-I" <>) includeDirectories ++ ["-"]
   let source = concatMap includeLine programs
   result <- liftIO $ try (readProcessWithExitCode compiler arguments source)
   case result of
      Left (_ :: IOException) -> throwError [XastCompilerNotFound compiler]
      Right (exitCode, out, err) -> do
         liftIO $ putStr out >> hPutStr stderr err
         unless (exitCode == ExitSuccess) $
            throwError [XastGeneratedCodeRejected compiler outputDirectory]

-- | Links @main.c@ with Flecs into the program. Flecs is compiled once per
--   mode into the output directory, and again only when @flecs.c@ is newer.
linkProgram
   :: String          -- ^ the C compiler
   -> BuildMode
   -> Maybe FilePath  -- ^ @--flecs@
   -> FilePath        -- ^ the output directory
   -> FilePath        -- ^ the program's name
   -> ExceptT [XastError] IO ()
linkProgram compiler mode flecsOption outputDirectory name = do
   (flecsDirectory, flecsSource) <- locateFlecs flecsOption
   flecsObject <- flecsObjectFor compiler mode flecsDirectory flecsSource outputDirectory
   let program = outputDirectory </> name
   let sources = [outputDirectory </> mainFilename, flecsObject]
   let includes = ["-I" <> outputDirectory, "-I" <> flecsDirectory]
   runCompiler compiler (programFlags mode ++ includes ++ sources ++ ["-o", program] ++ systemLibraries) program

-- | The directory of Flecs and its @flecs.c@.
locateFlecs :: Maybe FilePath -> ExceptT [XastError] IO (FilePath, FilePath)
locateFlecs flecsOption = do
   flecsDirectory <- liftIO (findFlecs flecsOption) >>= maybe (throwError [XastFlecsNotFound]) pure
   let flecsSource = flecsDirectory </> "flecs.c"
   sourceExists <- liftIO (doesFileExist flecsSource)
   unless sourceExists $
      throwError [XastFlecsSourceNotFound flecsDirectory]
   return (flecsDirectory, flecsSource)

-- | The object @xastc flecs@ compiled next to @flecs.c@, when it is not older
--   than it. Otherwise Flecs is compiled into the output directory, and again
--   only when @flecs.c@ is newer.
flecsObjectFor
   :: String    -- ^ the C compiler
   -> BuildMode
   -> FilePath  -- ^ the directory of Flecs
   -> FilePath  -- ^ its @flecs.c@
   -> FilePath  -- ^ the output directory
   -> ExceptT [XastError] IO FilePath
flecsObjectFor compiler mode flecsDirectory flecsSource outputDirectory = do
   let prebuilt = flecsDirectory </> flecsObjectName mode
       local = outputDirectory </> flecsObjectName mode
   prebuiltStale <- liftIO (isOlderThan prebuilt flecsSource)
   localStale <- liftIO (isOlderThan local flecsSource)
   when (prebuiltStale && localStale) $
      compileFlecs compiler mode flecsSource local
   return (if prebuiltStale then local else prebuilt)

-- | Compiles Flecs, saying so, as it takes a while.
compileFlecs
   :: String    -- ^ the C compiler
   -> BuildMode
   -> FilePath  -- ^ @flecs.c@
   -> FilePath  -- ^ the object
   -> ExceptT [XastError] IO ()
compileFlecs compiler mode flecsSource object = do
   liftIO $ hPutStrLn stderr ("Compiling Flecs (" <> modeName mode <> ") into " <> object)
   runCompiler compiler (["-c"] ++ flecsFlags mode ++ [flecsSource, "-o", object]) object

-- | E.g. @debug@.
modeName :: BuildMode -> String
modeName = \case
   Debug   -> "debug"
   Release -> "release"

-- | The flags of the program: a debug build keeps the checks and the debug information.
programFlags :: BuildMode -> [String]
programFlags = \case
   Debug   -> ["-O1", "-g"]
   Release -> ["-O2", "-DNDEBUG"]

-- | Flecs is always optimized. Its structures depend on @NDEBUG@, so it is
--   compiled with the same @NDEBUG@ as the program.
flecsFlags :: BuildMode -> [String]
flecsFlags = \case
   Debug   -> ["-O2"]
   Release -> ["-O2", "-DNDEBUG"]

-- | E.g. @flecs-debug.o@.
flecsObjectName :: BuildMode -> FilePath
flecsObjectName = \case
   Debug   -> "flecs-debug.o"
   Release -> "flecs-release.o"

-- | Whether a file is missing or older than the file it is made from.
isOlderThan :: FilePath -> FilePath -> IO Bool
isOlderThan made source = do
   exists <- doesFileExist made
   if not exists
      then pure True
      else (<) <$> getModificationTime made <*> getModificationTime source

-- | The libraries Flecs needs on this system.
systemLibraries :: [String]
systemLibraries = case os of
   "mingw32" -> ["-lws2_32", "-ldbghelp"]
   _         -> ["-lm", "-lpthread"]

-- | Runs the C compiler, printing what it prints; fails when it fails.
runCompiler
   :: String
   -> [String]  -- ^ the arguments
   -> FilePath  -- ^ what it makes, for the error
   -> ExceptT [XastError] IO ()
runCompiler compiler arguments made = do
   result <- liftIO $ try (readProcessWithExitCode compiler arguments "")
   case result of
      Left (_ :: IOException) -> throwError [XastCompilerNotFound compiler]
      Right (exitCode, out, err) -> do
         liftIO $ putStr out >> hPutStr stderr err
         unless (exitCode == ExitSuccess) $
            throwError [XastLinkFailed compiler made]

-- | E.g. @#include "src/Main.h"@.
includeLine :: CProgram -> String
includeLine program = "#include \"" <> program.path <> "\"\n"

-- | The directory with @flecs.h@: @--flecs@, otherwise @XAST_FLECS@,
--   otherwise the Flecs installed with xastc.
findFlecs :: Maybe FilePath -> IO (Maybe FilePath)
findFlecs flecsOption = do
   fromEnvironment <- lookupEnv "XAST_FLECS"
   case flecsOption <|> fromEnvironment of
      Just chosen -> pure (Just chosen)
      Nothing -> do
         candidates <- defaultFlecsDirectories
         installed <- filterM (doesFileExist . (</> "flecs.h")) candidates
         return (listToMaybe installed)

-- | Where the Flecs installed with xastc may be, the same places as Std,
--   e.g. @~/.local/share/xastc/flecs@.
defaultFlecsDirectories :: IO [FilePath]
defaultFlecsDirectories = do
   binDirectory <- takeDirectory <$> (getExecutablePath >>= canonicalizePath)
   userData <- getXdgDirectory XdgData ("xastc" </> "flecs")
   let installPrefix = takeDirectory binDirectory
   return
      [ installPrefix </> "share" </> "xastc" </> "flecs"
      , binDirectory </> "flecs"
      , userData
      ]

-- | Prints each module, or only the one asked for.
dumpModules :: Show a => Maybe Module -> (a -> Module) -> [a] -> IO ()
dumpModules wanted moduleOf items =
   forM_ items $ \item ->
      when (isWanted wanted (moduleOf item)) $ do
         putStrLn (show (bold (cyan (show (moduleOf item)))) <> ":")
         putStrLn (TL.unpack (pShowNoColor item))

-- | Whether to print a module: every one without @--module@.
isWanted :: Maybe Module -> Module -> Bool
isWanted wanted module' = maybe True (== module') wanted

-- | The programs of one module, e.g. @src/Main.h@ for @Main@, or all of them.
selectPrograms :: Maybe Module -> [CProgram] -> [CProgram]
selectPrograms wanted programs = case wanted of
   Nothing      -> programs
   Just module' -> filter (\program -> program.path == moduleToPath module' ".h") programs

-- | Runs a command and prints how it ended: the success line, e.g. "Check completed
--   with 2 warnings.", or the errors; for JSON, one object with everything it reported.
report
   :: MessageFormat
   -> String                                         -- ^ the command, e.g. @Check@
   -> (Messages -> ExceptT [XastError] IO Int)       -- ^ gives the number of warnings
   -> IO ExitCode
report format what action = do
   messages <- newMessages format
   handle (notImplemented messages what) $ runExceptT (action messages) >>= \case
      Left errors -> reportFailure messages what errors

      Right warnings -> do
         when (format == TextMessages) (printSuccess what warnings)
         finish messages Succeeded
         return ExitSuccess

printSuccess :: String -> Int -> IO ()
printSuccess what = \case
   0 -> print $ green $ bold (what <> " completed.")

   warnings -> putStrLn
      (  show (green (bold (what <> " completed ")))
      ++ show (yellow (bold ("with " <> show warnings <> " warnings")))
      ++ show (green (bold "."))
      )

-- | A feature that a stage does not support yet ends the command like any other error.
notImplemented :: Messages -> String -> NotImplemented -> IO ExitCode
notImplemented messages what raised = reportFailure messages what
   [ XastNotImplemented { feature = raised.feature, position = raised.position } ]

reportFailure :: Messages -> String -> [XastError] -> IO ExitCode
reportFailure messages what errors = do
   emit messages (foldMap toDiagnostic errors)
   when (messages.format == TextMessages) $ putStrLn
      (  show (red (bold (what <> " failed with ")))
      ++ show (yellow (bold (show (length errors))))
      ++ show (red (bold " errors."))
      )
   finish messages Failed
   return (ExitFailure 1)
