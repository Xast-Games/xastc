{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
module App where

import qualified Data.Map as M
import qualified Data.Text as T
import qualified SemAnalyzer as Analyzer
import qualified Toml

import Data.Text (Text)

import System.Directory (doesFileExist, makeAbsolute)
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
import Xast.Pipeline (BuildOptions (..), Generated (..), ProjectOptions (..), generateProject, runBuild)

tests :: Test
tests = TestList
   [ TestLabel "Config" configTests
   , TestLabel "Checks" checkTests
   , TestLabel "Main" mainTests
   , TestLabel "Running" runTests
   ]

configTests :: Test
configTests = TestList
   [ TestLabel "pipelines, the stop and the resources are read" $ TestCase $ do
      config <- decodedApp (counterApp "frames = 3")
      assertEqual "runs" [RunOnce, RunEveryFrame, RunAtExit] (map (.run) config.pipelines)
      assertEqual "systems" [["Greet"], ["Count"], ["Total"]] (map (.systems) config.pipelines)
      assertEqual "frames" (Just 3) config.stop.frames
      let counter = M.fromList [("n", ConfigInteger 10), ("rate", ConfigDouble 1.5)]
      assertEqual "resources" (M.fromList [("Counter", counter)]) config.resources

   , TestLabel "without [app.stop] the program has no number of frames" $ TestCase $ do
      config <- decodedApp (counterApp "")
      assertEqual "frames" Nothing config.stop.frames

   , TestLabel "a project without [app] is a library" $ TestCase $
      case Toml.decode xastConfigCodec (projectToml []) of
         Right config -> assertEqual "app" Nothing config.appConfig
         Left errors  -> assertFailure (show errors)

   , TestLabel "an unknown run is rejected" $ TestCase $
      case Toml.decode xastConfigCodec (projectToml (pipeline "\"twice\"" "Count")) of
         Right _ -> assertFailure "`twice` accepted"
         Left _  -> pure ()
   ]

checkTests :: Test
checkTests = TestList
   [ TestLabel "a system that is not declared" $ TestCase $
      assertAppRejected isUnknownSystem (pipeline "\"every-frame\"" "Count\", \"Nope")

   , TestLabel "a system in no pipeline" $ TestCase $
      assertAppRejected isNotScheduled (pipeline "\"every-frame\"" "Count")

   , TestLabel "a system in two pipelines" $ TestCase $
      assertAppRejected isScheduledTwice
         (pipeline "\"once\"" "Greet\", \"Total" ++ pipeline "\"every-frame\"" "Count\", \"Greet")

   , TestLabel "a resource that is not a singleton" $ TestCase $
      assertAppRejected isUnknownResource (allPipelines ++ ["[app.resources]", "Point = { n = 1 }"])

   , TestLabel "a resource without a field" $ TestCase $
      assertAppRejected isMissingField (allPipelines ++ ["[app.resources]", "Counter = { n = 1 }"])

   , TestLabel "a resource with a field its type does not have" $ TestCase $
      assertAppRejected isUnknownField (allPipelines ++ ["[app.resources]", "Counter = { n = 1, rate = 2.0, size = 3 }"])

   , TestLabel "a fraction for an integer field" $ TestCase $
      assertAppRejected isFieldValue (allPipelines ++ ["[app.resources]", "Counter = { n = 1.5, rate = 2.0 }"])

   , TestLabel "a system is named with its module" $ TestCase $ do
      source <- generatedMain (pipeline "\"once\"" "T.Greet\", \"T.Total" ++ pipeline "\"every-frame\"" "T.Count")
      assertHas source "ecs_run(world, ecs_id(T_Greet), 0, NULL);"
   ]

mainTests :: Test
mainTests = TestList
   [ TestLabel "the resources are created before the systems that run once" $ TestCase $ do
      source <- flatMain
      assertHas source "ecs_singleton_set(world, T_Counter, { .n = 10, .rate = 1.5 }); ecs_run(world, ecs_id(T_Greet), 0, NULL);"

   , TestLabel "a number of frames is a loop that writes the output out each frame" $ TestCase $ do
      source <- flatMain
      assertHas source "for (int32_t frame = 0; frame < 3; frame++) { ecs_progress(world, 0); fflush(stdout); }"

   , TestLabel "the systems that run at the exit come after the frames" $ TestCase $ do
      source <- flatMain
      assertHas source "} ecs_run(world, ecs_id(T_Total), 0, NULL); return ecs_fini(world);"

   , TestLabel "without a number of frames the loop runs until the world quits" $ TestCase $ do
      source <- generatedFile "main.c" (allPipelines ++ resources)
      assertHas (flat source) "while (ecs_progress(world, 0)) { fflush(stdout); }"

   , TestLabel "a system of every frame is in the phase of every frame, others in none" $ TestCase $ do
      source <- flat <$> generatedFile "xast_register.h" counterLines
      assertHas source ".name = \"T_Count\", .add = ecs_ids(ecs_dependson(EcsOnUpdate))"
      assertHas source ".name = \"T_Greet\" }),"

   , TestLabel "the id of every system is kept for main" $ TestCase $ do
      source <- generatedFile "xast_register.h" counterLines
      assertHas source "ECS_SYSTEM_DECLARE(T_Greet);"
      assertHas source "ecs_id(T_Greet) = ecs_system_init("

   , TestLabel "a resource without data is added to itself" $ TestCase $ do
      source <- generatedFile "main.c" (counterLines ++ ["Quit = {}"])
      assertHas source "ecs_add_id(world, T_Quit, T_Quit);"

   , TestLabel "a resource that no system uses" $ TestCase $
      assertAppRejected isUnusedResource (counterLines ++ ["Unused = {}"])

   , TestLabel "main is not a header" $ TestCase $ do
      source <- generatedFile "main.c" counterLines
      assertBool "#pragma once in main.c" (not ("#pragma once" `T.isInfixOf` source))
   ]

runTests :: Test
runTests = TestList
   [ TestLabel "examples/Hello prints what it is expected to" $ TestCase $
      lookupEnv "XAST_FLECS" >>= \case
         Nothing             -> pure ()  -- no Flecs to link with
         Just flecsDirectory -> do
            hasSource <- doesFileExist (flecsDirectory </> "flecs.c")
            if hasSource then assertExampleOutput "examples/Hello" else pure ()
   ]

-- | Builds an example, runs its program and compares what it prints.
assertExampleOutput :: FilePath -> Assertion
assertExampleOutput directory = do
   std <- makeAbsolute "std"
   let options = BuildOptions
         { project = ProjectOptions { directory = directory, stdDirectory = Just std, messageFormat = JsonMessages }
         , outputDirectory = Nothing
         , compiler = Just "gcc"
         , flecsDirectory = Nothing
         }
   built <- runBuild options
   assertEqual "build" ExitSuccess built
   program <- makeAbsolute (directory </> "build" </> "hello")
   (exitCode, out, _) <- readProcessWithExitCode program [] ""
   expected <- readFile (directory </> "expected-output.txt")
   assertEqual "exit code" ExitSuccess exitCode
   assertEqual "output" expected out

-- Helpers -------------------------------------------------------------------

-- | Module @T@ with a counter singleton and three systems.
declarations :: [Text]
declarations =
   [ "@Pod extern type Double;"
   , "@Singleton"
   , "@Pod"
   , "type Counter = Counter { n : Int, rate : Double };"
   , "@Pod"
   , "type Point = Point { n : Int };"
   , "@Singleton"
   , "type Quit = Quit;"
   , "@Singleton"
   , "type Unused = Unused;"
   , "system Greet with Counter -> ();"
   , "system Greet with counter = ();"
   , "system Count with *Counter -> Counter;"
   , "system Count with counter = counter { n = counter.n + 1 };"
   , "system Total with Counter, Quit -> ();"
   , "system Total with counter quit = ();"
   ]

-- | The @[app]@ of the counter, with the lines of its @[app.stop]@.
counterApp :: Text -> [Text]
counterApp stop = allPipelines ++ ["[app.stop]", stop] ++ resources

counterLines :: [Text]
counterLines = counterApp "frames = 3"

allPipelines :: [Text]
allPipelines =
   pipeline "\"once\"" "Greet"
      ++ pipeline "\"every-frame\"" "Count"
      ++ pipeline "\"at-exit\"" "Total"

resources :: [Text]
resources = ["[app.resources]", "Counter = { n = 10, rate = 1.5 }"]

-- | One @[[app.pipeline]]@; the systems are written inside the quotes of one string.
pipeline :: Text -> Text -> [Text]
pipeline run systems =
   [ "[[app.pipeline]]"
   , "name = \"p\""
   , "run = " <> run
   , "systems = [\"" <> systems <> "\"]"
   ]

-- | An xast.toml of module @T@ with the lines of its @[app]@, if any.
projectToml :: [Text] -> Text
projectToml appLines = T.unlines $
   [ "[project]"
   , "name = \"t\""
   , "version = \"0.1.0\""
   , "modules = [\"T\"]"
   , "[api]"
   , "labels = []"
   , "components = []"
   ] ++ (if null appLines then [] else "[app]" : appLines)

decodedApp :: [Text] -> IO AppConfig
decodedApp appLines = case Toml.decode xastConfigCodec (projectToml appLines) of
   Right config -> maybe (assertFailure "no [app]") pure config.appConfig
   Left errors  -> assertFailure (show errors)

-- | The code of module @T@ built with the @[app]@.
generated :: [Text] -> IO (Either [XastError] Generated)
generated appLines = do
   config <- case Toml.decode xastConfigCodec (projectToml appLines) of
      Right config -> pure config
      Left errors  -> assertFailure (show errors)
   let package = Package { name = "t", directory = ".", config = config }
   Analyzer.analyze (Analyzer.inModule declarations) >>= \case
      Left errors    -> assertFailure ("unexpected errors: " <> show errors)
      Right analysis -> pure (generateProject package analysis)

generatedFile :: FilePath -> [Text] -> IO Text
generatedFile path appLines = generated appLines >>= \case
   Left errors -> assertFailure ("unexpected errors: " <> show errors)
   Right code  -> case filter (\program -> program.path == path) code.programs of
      [program] -> pure (T.pack (show (prettyProgram program)))
      _         -> assertFailure ("no " <> path)

generatedMain :: [Text] -> IO Text
generatedMain appLines = flat <$> generatedFile "main.c" (appLines ++ resources)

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

isUnknownSystem, isNotScheduled, isScheduledTwice, isUnknownResource, isUnusedResource, isMissingField, isUnknownField, isFieldValue :: AppError -> Bool
isUnknownSystem = \case { AppUnknownSystem {} -> True; _ -> False }
isNotScheduled = \case { AppSystemNotScheduled {} -> True; _ -> False }
isScheduledTwice = \case { AppSystemScheduledTwice {} -> True; _ -> False }
isUnknownResource = \case { AppUnknownResource {} -> True; _ -> False }
isUnusedResource = \case { AppUnusedResource {} -> True; _ -> False }
isMissingField = \case { AppMissingField {} -> True; _ -> False }
isUnknownField = \case { AppUnknownField {} -> True; _ -> False }
isFieldValue = \case { AppFieldValue {} -> True; _ -> False }
