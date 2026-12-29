{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
module App where

import qualified Data.Text as T
import qualified SemAnalyzer as Analyzer
import qualified Toml
import qualified Xast.Utils.List as L

import Control.Monad (forM_)
import Control.Monad.Except (runExceptT)

import Data.Text (Text)

import System.Directory (createDirectoryIfMissing, doesFileExist, getTemporaryDirectory, makeAbsolute, removeDirectoryRecursive)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process (readProcessWithExitCode)

import Test.HUnit

import Xast.Codegen.C.Pretty (prettyProgram)
import Xast.Codegen.C.Types (CProgram (..))
import Xast.Config
import Xast.Error.Pretty (MessageFormat (..))
import Xast.Error.Types (AppError (..), XastError (..))
import Xast.Package (Package (..))
import Xast.Pipeline (BuildMode (..), BuildOptions (..), Generated (..), ProjectOptions (..), flecsFlags, flecsObjectFor, flecsObjectName, generateProject, programFlags, runBuild)

tests :: Test
tests = TestList
   [ TestLabel "Config" configTests
   , TestLabel "Checks" checkTests
   , TestLabel "Main" mainTests
   , TestLabel "Running" runTests
   ]

configTests :: Test
configTests = TestList
   [ TestLabel "the pipelines and the stop are read" $ TestCase $ do
      config <- decodedApp (counterApp "frames = 3")
      assertEqual "names" ["Setup", "Update", "Shutdown"] (map (.name) config.pipelines)
      assertEqual "runs" [RunOnce, RunEveryFrame, RunAtExit] (map (.run) config.pipelines)
      assertEqual "default" (Just "Update") config.defaultPipeline
      assertEqual "frames" (Just 3) config.stop.frames

   , TestLabel "without default-pipeline there is none" $ TestCase $ do
      config <- decodedApp (pipeline "Update" "\"every-frame\"")
      assertEqual "default" Nothing config.defaultPipeline

   , TestLabel "without [app.stop] the program has no number of frames" $ TestCase $ do
      config <- decodedApp (counterApp "")
      assertEqual "frames" Nothing config.stop.frames

   , TestLabel "a project without [app] is a library" $ TestCase $
      case Toml.decode xastConfigCodec (projectToml []) of
         Right config -> assertEqual "app" Nothing config.appConfig
         Left errors  -> assertFailure (show errors)

   , TestLabel "an unknown run is rejected" $ TestCase $
      case Toml.decode xastConfigCodec (projectToml (pipeline "Update" "\"twice\"")) of
         Right _ -> assertFailure "`twice` accepted"
         Left _  -> pure ()
   ]

checkTests :: Test
checkTests = TestList
   [ TestLabel "a system in a pipeline that [app] does not declare" $ TestCase $
      assertAppRejected isUnknownPipeline
         (defaultUpdate ++ pipeline "Update" "\"every-frame\"" ++ pipeline "Shutdown" "\"at-exit\"")

   , TestLabel "a system without @Pipeline and without a default pipeline" $ TestCase $
      assertAppRejected isNoPipeline
         (pipeline "Setup" "\"once\"" ++ pipeline "Update" "\"every-frame\"" ++ pipeline "Shutdown" "\"at-exit\"")

   , TestLabel "a default pipeline that [app] does not declare" $ TestCase $
      assertAppRejected isUnknownDefaultPipeline
         ("default-pipeline = \"Nope\"" : pipeline "Setup" "\"once\"" ++ pipeline "Shutdown" "\"at-exit\"")

   , TestLabel "a pipeline declared twice" $ TestCase $
      assertAppRejected isPipelineDeclaredTwice (allPipelines ++ pipeline "Update" "\"every-frame\"")

   , TestLabel "the systems of a pipeline run in the order they are written" $ TestCase $ do
      source <- flat <$> generatedFileOf (Analyzer.inModule orderedDeclarations) "xast_register.h" (defaultUpdate ++ pipeline "Update" "\"every-frame\"")
      assertInOrder source ["ecs_id(T_Zed) =", "ecs_id(T_Abc) ="]

   , TestLabel "a module runs after the modules it imports" $ TestCase $ do
      source <- flat <$> generatedFileIn ["T", "U"] importingSources "xast_register.h" (defaultUpdate ++ pipeline "Update" "\"every-frame\"")
      assertInOrder source ["ecs_id(U_First) =", "ecs_id(T_Second) ="]
   ]

-- | Two systems written in the reverse order of their names.
orderedDeclarations :: [Text]
orderedDeclarations =
   [ "system Zed -> ();", "system Zed = ();"
   , "system Abc -> ();", "system Abc = ();"
   ]

-- | Module @T@, listed first, imports module @U@.
importingSources :: [Text]
importingSources =
   [ T.unlines ["module T exports *", "use U *", "system Second -> ();", "system Second = ();"]
   , T.unlines ["module U exports *", "system First -> ();", "system First = ();"]
   ]

-- | The texts are in the source, in this order.
assertInOrder :: Text -> [Text] -> Assertion
assertInOrder source texts =
   let positions = L.forEach texts $ \text -> T.length (fst (T.breakOn text source))
       found = all (`T.isInfixOf` source) texts
   in assertBool ("not in order " <> show texts <> " in\n" <> T.unpack source) (found && and (zipWith (<) positions (drop 1 positions)))

mainTests :: Test
mainTests = TestList
   [ TestLabel "the systems that run once come before the frames" $ TestCase $ do
      source <- flatMain
      assertHas source "setvbuf(stdout, NULL, _IOFBF, 65536); ecs_run(world, ecs_id(T_Greet), 0, NULL); for"

   , TestLabel "a number of frames is a loop that writes the output out each frame" $ TestCase $ do
      source <- flatMain
      assertHas source "for (int32_t frame = 0; frame < 3; frame++) { ecs_progress(world, 0); fflush(stdout); }"

   , TestLabel "the systems that run at the exit come after the frames" $ TestCase $ do
      source <- flatMain
      assertHas source "} ecs_run(world, ecs_id(T_Total), 0, NULL); return ecs_fini(world);"

   , TestLabel "without a number of frames the loop runs until the world quits" $ TestCase $ do
      source <- generatedFile "main.c" allPipelines
      assertHas (flat source) "while (ecs_progress(world, 0)) { fflush(stdout); }"

   , TestLabel "a system of every frame is in the phase of every frame, others in none" $ TestCase $ do
      source <- flat <$> generatedFile "xast_register.h" counterLines
      assertHas source ".name = \"T_Count\", .add = ecs_ids(ecs_dependson(EcsOnUpdate))"
      assertHas source ".name = \"T_Greet\" }),"

   , TestLabel "the id of every system is kept for main" $ TestCase $ do
      source <- generatedFile "xast_register.h" counterLines
      assertHas source "ECS_SYSTEM_DECLARE(T_Greet);"
      assertHas source "ecs_id(T_Greet) = ecs_system_init("

   , TestLabel "main is not a header" $ TestCase $ do
      source <- generatedFile "main.c" counterLines
      assertBool "#pragma once in main.c" (not ("#pragma once" `T.isInfixOf` source))

   , TestLabel "without a system that creates Quit main does not look for it" $ TestCase $ do
      source <- flatMain
      assertBool "Quit in main" (not ("Quit" `T.isInfixOf` source))

   , TestLabel "Quit ends the frames before the next one" $ TestCase $ do
      source <- flat <$> generatedFileOf quittingSources "main.c" quittingLines
      assertHas source ("for (int32_t frame = 0; frame < 3; frame++) { if (" <> quitExists <> ") { break; } ecs_progress(world, 0);")

   , TestLabel "without a number of frames the loop also ends with Quit" $ TestCase $ do
      source <- flat <$> generatedFileOf quittingSources "main.c" (defaultUpdate ++ pipeline "Update" "\"every-frame\"")
      assertHas source ("while (!" <> quitExists <> " && ecs_progress(world, 0)) { fflush(stdout); }")

   , TestLabel "main returns the code of Quit, or 0 without it" $ TestCase $ do
      source <- flat <$> generatedFileOf quittingSources "main.c" quittingLines
      assertHas source ("int32_t code = " <> quitExists <> " ? (*ecs_singleton_get(world, Std_ControlFlow_Quit)).code : 0; ecs_fini(world); return code;")
   ]

-- | @Std.ControlFlow@ with its @Quit@, and module @T@ with a system that creates it.
quittingSources :: [Text]
quittingSources =
   [ T.unlines
      [ "module Std.ControlFlow exports *"
      , "@Pod extern type Int;"
      , "@Resource"
      , "@Pod"
      , "type Quit = Quit { code : Int };"
      ]
   , T.unlines
      [ "module T exports *"
      , "use Std.ControlFlow { Quit }"
      , "system Stop -> Quit;"
      , "system Stop = Quit 7;"
      ]
   ]

quittingLines :: [Text]
quittingLines = defaultUpdate ++ pipeline "Update" "\"every-frame\"" ++ ["[app.stop]", "frames = 3"]

quitExists :: Text
quitExists = "ecs_has_id(world, ecs_id(Std_ControlFlow_Quit), ecs_id(Std_ControlFlow_Quit))"

runTests :: Test
runTests = TestList
   [ TestLabel "examples/Hello prints what it is expected to" $ TestCase $
      lookupEnv "XAST_FLECS" >>= \case
         Nothing             -> pure ()  -- no Flecs to link with
         Just flecsDirectory -> do
            hasSource <- doesFileExist (flecsDirectory </> "flecs.c")
            if hasSource then assertExampleOutput "examples/Hello" "hello" Debug ExitSuccess else pure ()

   , TestLabel "examples/Countdown removes its countdown and quits with the code of Quit" $ TestCase $
      lookupEnv "XAST_FLECS" >>= \case
         Nothing             -> pure ()
         Just flecsDirectory -> do
            hasSource <- doesFileExist (flecsDirectory </> "flecs.c")
            if hasSource then assertExampleOutput "examples/Countdown" "countdown" Debug (ExitFailure 7) else pure ()

   , TestLabel "examples/Spawn creates entities that the next frames move" $ TestCase $
      lookupEnv "XAST_FLECS" >>= \case
         Nothing             -> pure ()
         Just flecsDirectory -> do
            hasSource <- doesFileExist (flecsDirectory </> "flecs.c")
            if hasSource then assertExampleOutput "examples/Spawn" "spawn" Debug ExitSuccess else pure ()

   , TestLabel "a release build of examples/Countdown prints the same" $ TestCase $
      lookupEnv "XAST_FLECS" >>= \case
         Nothing             -> pure ()
         Just flecsDirectory -> do
            hasSource <- doesFileExist (flecsDirectory </> "flecs.c")
            if hasSource then assertExampleOutput "examples/Countdown" "countdown" Release (ExitFailure 7) else pure ()

   -- the structures of Flecs depend on NDEBUG
   , TestLabel "Flecs is compiled with the NDEBUG of the program" $ TestCase $
      forM_ [Debug, Release] $ \mode ->
         assertEqual (show mode) ("-DNDEBUG" `elem` programFlags mode) ("-DNDEBUG" `elem` flecsFlags mode)

   , TestLabel "each mode keeps its own Flecs object" $ TestCase $
      assertBool "one object" (flecsObjectName Debug /= flecsObjectName Release)

   , TestLabel "Flecs compiled next to flecs.c is linked without compiling it" $ TestCase $
      withFlecsDirectory $ \flecsDirectory output -> do
         writeFile (flecsDirectory </> "flecs-debug.o") ""
         -- a compiler that does not exist fails if anything is compiled
         chosen <- runExceptT (flecsObjectFor "no-such-cc" Debug flecsDirectory (flecsDirectory </> "flecs.c") output)
         case chosen of
            Right object -> assertEqual "object" (flecsDirectory </> "flecs-debug.o") object
            Left errors  -> assertFailure (show errors)

   , TestLabel "without Flecs compiled next to flecs.c it is compiled into build/" $ TestCase $
      withFlecsDirectory $ \flecsDirectory output -> do
         chosen <- runExceptT (flecsObjectFor "gcc" Release flecsDirectory (flecsDirectory </> "flecs.c") output)
         case chosen of
            Right object -> assertEqual "object" (output </> "flecs-release.o") object
            Left errors  -> assertFailure (show errors)
         compiled <- doesFileExist (output </> "flecs-release.o")
         assertBool "not compiled" compiled

   , TestLabel "only a release build drops the checks" $ TestCase $ do
      assertBool "debug" ("-DNDEBUG" `notElem` programFlags Debug)
      assertBool "release" ("-DNDEBUG" `elem` programFlags Release)
   ]

-- | A directory with a tiny @flecs.c@ and an empty output directory, removed afterwards.
withFlecsDirectory :: (FilePath -> FilePath -> Assertion) -> Assertion
withFlecsDirectory check = do
   temporary <- getTemporaryDirectory
   let root = temporary </> "xastc-flecs-test"
       flecsDirectory = root </> "flecs"
       output = root </> "build"
   createDirectoryIfMissing True flecsDirectory
   createDirectoryIfMissing True output
   writeFile (flecsDirectory </> "flecs.c") "int flecs_test;\n"
   check flecsDirectory output
   removeDirectoryRecursive root

-- | Builds an example, runs its program and compares what it prints and its exit code.
assertExampleOutput
   :: FilePath  -- ^ the example
   -> FilePath  -- ^ its program, named after the project
   -> BuildMode
   -> ExitCode
   -> Assertion
assertExampleOutput directory name mode expectedExit = do
   std <- makeAbsolute "std"
   let options = BuildOptions
         { project = ProjectOptions { directory = directory, stdDirectory = Just std, messageFormat = JsonMessages }
         , outputDirectory = Nothing
         , compiler = Just "gcc"
         , flecsDirectory = Nothing
         , mode = mode
         }
   built <- runBuild options
   assertEqual "build" ExitSuccess built
   program <- makeAbsolute (directory </> "build" </> name)
   (exitCode, out, _) <- readProcessWithExitCode program [] ""
   expected <- readFile (directory </> "expected-output.txt")
   assertEqual "exit code" expectedExit exitCode
   assertEqual "output" expected out

-- Helpers -------------------------------------------------------------------

-- | Module @T@ with a counter resource, a system that creates it and two that use it.
declarations :: [Text]
declarations =
   [ "@Resource"
   , "@Pod"
   , "type Counter = Counter { n : Int };"
   , "@Pipeline(Setup)"
   , "system Greet -> Counter;"
   , "system Greet = Counter { n = 10 };"
   , "system Count with *Counter -> Counter;"
   , "system Count with counter = counter { n = counter.n + 1 };"
   , "@Pipeline(Shutdown)"
   , "system Total with Counter -> ();"
   , "system Total with counter = ();"
   ]

-- | The @[app]@ of the counter, with the lines of its @[app.stop]@.
counterApp :: Text -> [Text]
counterApp stop = allPipelines ++ ["[app.stop]", stop]

counterLines :: [Text]
counterLines = counterApp "frames = 3"

-- | Setup, the default Update, and Shutdown.
allPipelines :: [Text]
allPipelines =
   defaultUpdate
      ++ pipeline "Setup" "\"once\""
      ++ pipeline "Update" "\"every-frame\""
      ++ pipeline "Shutdown" "\"at-exit\""

-- | The systems without @Pipeline are in Update; it comes before every table of @[app]@.
defaultUpdate :: [Text]
defaultUpdate = ["default-pipeline = \"Update\""]

-- | One @[[app.pipeline]]@ with its name and its run, as written in TOML.
pipeline :: Text -> Text -> [Text]
pipeline name run =
   [ "[[app.pipeline]]"
   , "name = \"" <> name <> "\""
   , "run = " <> run
   ]

-- | An xast.toml of module @T@ with the lines of its @[app]@, if any.
projectToml :: [Text] -> Text
projectToml = projectTomlOf ["T"]

-- | An xast.toml of the modules with the lines of its @[app]@, if any.
projectTomlOf :: [Text] -> [Text] -> Text
projectTomlOf modules appLines = T.unlines $
   [ "[project]"
   , "name = \"t\""
   , "version = \"0.1.0\""
   , "modules = [" <> T.intercalate ", " (map (\name -> "\"" <> name <> "\"") modules) <> "]"
   , "[api]"
   , "pipelines = []"
   , "components = []"
   ] ++ (if null appLines then [] else "[app]" : appLines)

decodedApp :: [Text] -> IO AppConfig
decodedApp appLines = case Toml.decode xastConfigCodec (projectToml appLines) of
   Right config -> maybe (assertFailure "no [app]") pure config.appConfig
   Left errors  -> assertFailure (show errors)

-- | The code of module @T@ built with the @[app]@.
generated :: [Text] -> IO (Either [XastError] Generated)
generated = generatedOf (Analyzer.inModule declarations)

-- | The code of the modules built with the @[app]@.
generatedOf :: [Text] -> [Text] -> IO (Either [XastError] Generated)
generatedOf = generatedIn ["T"]

-- | The code of the modules built as a project of the listed modules.
generatedIn :: [Text] -> [Text] -> [Text] -> IO (Either [XastError] Generated)
generatedIn modules sources appLines = do
   config <- case Toml.decode xastConfigCodec (projectTomlOf modules appLines) of
      Right config -> pure config
      Left errors  -> assertFailure (show errors)
   let package = Package { name = "t", directory = ".", config = config }
   Analyzer.analyze sources >>= \case
      Left errors    -> assertFailure ("unexpected errors: " <> show errors)
      Right analysis -> pure (generateProject package analysis)

generatedFile :: FilePath -> [Text] -> IO Text
generatedFile = generatedFileOf (Analyzer.inModule declarations)

generatedFileOf :: [Text] -> FilePath -> [Text] -> IO Text
generatedFileOf = generatedFileIn ["T"]

generatedFileIn :: [Text] -> [Text] -> FilePath -> [Text] -> IO Text
generatedFileIn modules sources path appLines = generatedIn modules sources appLines >>= \case
   Left errors -> assertFailure ("unexpected errors: " <> show errors)
   Right code  -> case filter (\program -> program.path == path) code.programs of
      [program] -> pure (T.pack (show (prettyProgram program)))
      _         -> assertFailure ("no " <> path)

generatedMain :: [Text] -> IO Text
generatedMain appLines = flat <$> generatedFile "main.c" appLines

flatMain :: IO Text
flatMain = flat <$> generatedFile "main.c" counterLines

-- | The code with every run of spaces and new lines as one space.
flat :: Text -> Text
flat = T.unwords . T.words

assertAppRejected :: (AppError -> Bool) -> [Text] -> Assertion
assertAppRejected isExpected appLines = generated appLines >>= \case
   Left errors -> assertBool ("other errors: " <> show errors) (any (isAppError isExpected) errors)
   Right _     -> assertFailure "the [app] is accepted"

isAppError :: (AppError -> Bool) -> XastError -> Bool
isAppError isExpected = \case
   XastAppError details -> isExpected details
   _                    -> False

assertHas :: Text -> Text -> Assertion
assertHas source expected =
   assertBool ("no `" <> T.unpack expected <> "` in\n" <> T.unpack source) (expected `T.isInfixOf` source)

isUnknownPipeline, isNoPipeline, isUnknownDefaultPipeline, isPipelineDeclaredTwice :: AppError -> Bool
isUnknownPipeline = \case { AppUnknownPipeline {} -> True; _ -> False }
isNoPipeline = \case { AppNoPipeline {} -> True; _ -> False }
isUnknownDefaultPipeline = \case { AppUnknownDefaultPipeline {} -> True; _ -> False }
isPipelineDeclaredTwice = \case { AppPipelineDeclaredTwice {} -> True; _ -> False }
