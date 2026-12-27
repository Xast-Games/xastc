{-# LANGUAGE OverloadedStrings #-}
module Xast.Package where

import qualified Data.Map as M
import qualified Toml

import Control.Applicative ((<|>))
import Control.Monad (unless, filterM, foldM)
import Control.Monad.Except
import Control.Monad.IO.Class (MonadIO (liftIO))

import Data.Either (partitionEithers)
import Data.Text (pack)

import System.Directory (XdgDirectory (XdgData), canonicalizePath, doesFileExist, getXdgDirectory)
import System.Environment (getExecutablePath, lookupEnv)
import System.FilePath ((</>), takeDirectory)

import Xast.AST
import Xast.Config (XastConfig (..), ProjectConfig (..), Dependency (..), xastConfigCodec)
import Xast.Error.Types (XastError (..))
import Xast.Parser.Program (parseProgram)
import Xast.Utils.Generic ((|>))

-- | A project or one of its dependencies.
data Package = Package
   { name      :: PackageName
   , directory :: FilePath
   , config    :: XastConfig
   }

preludeImport :: Program Parsed -> Located ImportDef
preludeImport prog = Located
   { location = prog.moduleDef.location
   , node = ImportDef
      { importModule = Module [Ident "Std", Ident "Prelude"]
      , payload      = ImpFull
      } 
   }

-- | The project and every package it depends on, dependencies first.
--   Every package except std depends on std.
loadPackages
   :: Maybe FilePath  -- ^ Std's directory, if given on the command line
   -> FilePath        -- ^ the project
   -> ExceptT [XastError] IO [Package]
loadPackages stdOverride projectDirectory = do
   project <- loadPackage projectDirectory
   candidates <- liftIO (stdCandidates stdOverride)
   found <- liftIO (filterM hasPackageConfig candidates)
   case found of
      stdDirectory : _ -> visitPackage stdDirectory [] [] project
      [] | project.name == stdPackageName -> visitPackage projectDirectory [] [] project
         | otherwise -> throwError [XastStdNotFound candidates]

-- | Where Std may be. @--std@ or @XAST_STD@ is the only place when given;
--   otherwise, e.g. for @/usr/local/bin/xastc@:
--
--   > /usr/local/share/xastc/std   -- installed with the binary
--   > /usr/local/bin/std           -- next to the binary
--   > ~/.local/share/xastc/std     -- per user (the platform's data directory)
stdCandidates :: Maybe FilePath -> IO [FilePath]
stdCandidates stdOverride = do
   fromEnvironment <- lookupEnv "XAST_STD"
   case stdOverride <|> fromEnvironment of
      Just chosen -> pure [chosen]
      Nothing     -> defaultStdDirectories

defaultStdDirectories :: IO [FilePath]
defaultStdDirectories = do
   binDirectory <- takeDirectory <$> (getExecutablePath >>= canonicalizePath)
   userData <- getXdgDirectory XdgData ("xastc" </> "std")
   let installPrefix = takeDirectory binDirectory
   return
      [ installPrefix </> "share" </> "xastc" </> "std"
      , binDirectory </> "std"
      , userData
      ]

hasPackageConfig :: FilePath -> IO Bool
hasPackageConfig directory = doesFileExist (directory </> "xast.toml")

-- | Adds a package after its dependencies.
visitPackage
   :: FilePath       -- ^ Std
   -> [PackageName]  -- ^ packages being visited, innermost first
   -> [Package]      -- ^ packages loaded so far
   -> Package
   -> ExceptT [XastError] IO [Package]
visitPackage stdDirectory visiting loaded package
   | package.name `elem` visiting =
      throwError [XastPackageCycle (cycleOf package.name visiting)]
   | any (\other -> other.name == package.name) loaded =
      pure loaded
   | otherwise = do
      dependencies <- mapM loadPackage (dependencyDirectories stdDirectory package)
      let visitDependency = visitPackage stdDirectory (package.name : visiting)
      loadedWithDependencies <- foldM visitDependency loaded dependencies
      return (loadedWithDependencies ++ [package])

-- | The cycle a package closes, e.g. @[a, b, a]@ when @a@ is reached again
--   while visiting @[b, a]@.
cycleOf
   :: PackageName
   -> [PackageName]  -- ^ packages being visited, innermost first
   -> [PackageName]
cycleOf package visiting =
   let between = visiting
         |> takeWhile (/= package)
         |> reverse
   in [package] ++ between ++ [package]

-- | Directories of a package's dependencies, Std included.
dependencyDirectories :: FilePath -> Package -> [FilePath]
dependencyDirectories stdDirectory package =
   let dependencies = package.config.dependencies
       listed = dependencies
         |> M.elems
         |> map (\dependency -> package.directory </> dependency.path)
       needsStd = package.name /= stdPackageName && M.notMember stdPackageName dependencies
   in [stdDirectory | needsStd] ++ listed

-- | Loads the xast.toml of the package in a directory.
loadPackage :: FilePath -> ExceptT [XastError] IO Package
loadPackage directory = do
   let configFile = directory </> "xast.toml"
   configFileExists <- liftIO $ doesFileExist configFile
   unless configFileExists $
      throwError [XastFileNotFound "xast.toml" directory]

   decoded <- Toml.decodeFileEither xastConfigCodec configFile
   config <- case decoded of
      Left errors -> throwError (XastTomlDecodeError configFile <$> errors)
      Right found -> pure found

   return Package
      { name      = config.projectConfig.name
      , directory = directory
      , config    = config
      }

-- | The package of every module. Two packages may not declare the same module.
modulePackages :: [Package] -> Either [XastError] (M.Map Module PackageName)
modulePackages packages =
   let entries =
         [ (module', package.name)
         | package <- packages
         , module' <- package.config.projectConfig.modules
         ]
   in foldM addModulePackage M.empty entries

addModulePackage
   :: M.Map Module PackageName
   -> (Module, PackageName)
   -> Either [XastError] (M.Map Module PackageName)
addModulePackage known (module', package) = case M.lookup module' known of
   Just other | other /= package -> Left [XastDuplicateModule module' other package]
   _                             -> Right (M.insert module' package known)

-- | Parses every module of a package.
parsePackage :: Package -> ExceptT [XastError] IO [Program Parsed]
parsePackage package = do
   let modules = package.config.projectConfig.modules
   missingModules <- liftIO $ filterM
      (\module' -> not <$> doesFileExist (package.directory </> moduleToPath module' ".xst"))
      modules

   case missingModules of
      (module' : _) -> throwError [XastModuleNotFound module' package.directory]
      []            -> pure ()

   results <- liftIO $ traverse (parseOne package.directory) modules
   let (errors, programs) = partitionEithers results
   unless (null errors) $
      throwError errors
   return programs

parseOne :: FilePath -> Module -> IO (Either XastError (Program Parsed))
parseOne directory module_ = runExceptT $ do
   let filepath = directory </> moduleToPath module_ ".xst"
   code <- liftIO $ readFile filepath
   program <- ExceptT $ pure $ parseProgram filepath (pack code)
   checkModuleName module_ program
   return program

-- | A module must be declared in the file its name points to,
--   e.g. module @MyModule.MyUtils@ in @src/MyModule/MyUtils.xst@.
checkModuleName
   :: Monad m
   => Module          -- ^ the module the file was loaded for
   -> Program Parsed
   -> ExceptT XastError m ()
checkModuleName expected program =
   let declared = program.moduleDef.name
       mismatch = XastModuleNameMismatch
         { location = program.moduleDef.location
         , expected = expected
         , declared = declared
         }
   in unless (declared == expected) $
         throwError mismatch
