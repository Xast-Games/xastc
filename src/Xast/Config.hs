{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
module Xast.Config where

import qualified Data.Bifunctor as Bifunctor
import qualified Data.Map as M
import qualified Data.Text as T

import Data.Maybe (fromMaybe)
import Data.Text  

import GHC.Generics (Generic)

import Text.Megaparsec (runParser, errorBundlePretty)

import Toml

import Validation (Validation (..))

import Xast.AST
import Xast.Parser.Headers (module')

data XastConfig = XastConfig
   { projectConfig   :: ProjectConfig
   , apiConfig       :: ApiConfig
   , dependencies    :: M.Map PackageName Dependency  -- ^ Std is not listed: every package but std gets it
   , appConfig       :: Maybe AppConfig               -- ^ only a standalone program has @[app]@
   }
   deriving (Eq, Show, Generic)

xastConfigCodec :: TomlCodec XastConfig
xastConfigCodec = XastConfig
   <$> Toml.table projectConfigCodec "project"  .= (.projectConfig)
   <*> Toml.table apiConfigCodec     "api"      .= (.apiConfig)
   <*> dependenciesCodec "dependencies"         .= (.dependencies)
   <*> optionalTable appConfigCodec "app"      .= (.appConfig)

-- | A package this one uses, e.g. @physics = { path = "../physics" }@.
newtype Dependency = Dependency
   { path :: FilePath  -- ^ relative to the package that depends on it
   }
   deriving (Eq, Show, Generic)

-- | An optional table of dependencies, empty when missing.
dependenciesCodec :: Toml.Key -> TomlCodec (M.Map PackageName Dependency)
dependenciesCodec key =
   let dependencyCodec = Dependency <$> Toml.string "path" .= (.path)
       tableCodec = Toml.tableMap Toml._KeyText (Toml.table dependencyCodec) key
   in Toml.dimap Just (fromMaybe M.empty) (Toml.dioptional tableCodec)

data ProjectConfig = ProjectConfig
   { name      :: Text
   , version   :: ProjectVersion
   , author    :: Maybe Text
   , modules   :: [Module]
   }
   deriving (Eq, Show, Generic)

projectConfigCodec :: TomlCodec ProjectConfig
projectConfigCodec = ProjectConfig
   <$> Toml.text                  "name"    .= (.name)
   <*> projectVersionCodec        "version" .= (.version)
   <*> Toml.dioptional (Toml.text "author") .= (.author)
   <*> projectModulesCodec        "modules" .= (.modules)

projectModulesCodec :: Toml.Key -> TomlCodec [Module]
projectModulesCodec = Toml.arrayOf (Toml._TextBy showModule parseModule) 

showModule :: Module -> Text
showModule = T.pack . show

parseModule :: Text -> Either Text Module
parseModule s = 
   let result = runParser module' "filename" s
   in Bifunctor.first (T.pack . errorBundlePretty) result

data ProjectVersion = ProjectVersion Int Int Int
   deriving Eq

instance Show ProjectVersion where
   show :: ProjectVersion -> String
   show (ProjectVersion maj minv pat) =
      show maj <> "." <> show minv <> "." <> show pat

projectVersionCodec :: Toml.Key -> TomlCodec ProjectVersion
projectVersionCodec = Toml.textBy showVersion parseVersion

showVersion :: ProjectVersion -> Text
showVersion = T.pack . show

parseVersion :: Text -> Either Text ProjectVersion
parseVersion s = 
   case split (=='.') s of
      [majT, minT, patT] -> do
         maj   <- parsePart "major" majT
         minv  <- parsePart "minor" minT
         pat   <- parsePart "patch" patT
         return $ ProjectVersion maj minv pat

      _ -> 
         Left $ "invalid version: " <> s

parsePart :: Text -> Text -> Either Text Int
parsePart name t =
   case reads (unpack t) of
      [(v, "")] -> Right v
      _ -> Left $
         "invalid " <> name <> " version: " <> t

data ApiConfig = ApiConfig
   { labels :: [Text]
   , components :: [Text]
   }
   deriving (Eq, Show, Generic)

apiConfigCodec :: TomlCodec ApiConfig
apiConfigCodec = ApiConfig
   <$> Toml.arrayOf Toml._Text "labels"     .= (.labels)
   <*> Toml.arrayOf Toml._Text "components" .= (.components)

-- | The @[app]@ table: how the generated @main@ runs the systems.
data AppConfig = AppConfig
   { pipelines :: [PipelineConfig]
   , stop      :: StopConfig
   , resources :: M.Map Text (M.Map Text ConfigValue)  -- ^ singleton type → field → value
   }
   deriving (Eq, Show, Generic)

appConfigCodec :: TomlCodec AppConfig
appConfigCodec = AppConfig
   <$> Toml.list pipelineConfigCodec "pipeline" .= (.pipelines)
   <*> stopConfigCodec "stop"                   .= (.stop)
   <*> resourcesCodec "resources"               .= (.resources)

-- | One @[[app.pipeline]]@.
data PipelineConfig = PipelineConfig
   { name    :: Text
   , run     :: PipelineRun
   , systems :: [Text]  -- ^ in the order they run
   }
   deriving (Eq, Show, Generic)

pipelineConfigCodec :: TomlCodec PipelineConfig
pipelineConfigCodec = PipelineConfig
   <$> Toml.text                     "name"    .= (.name)
   <*> Toml.textBy showRun parseRun  "run"     .= (.run)
   <*> Toml.arrayOf Toml._Text       "systems" .= (.systems)

-- | When a pipeline runs.
data PipelineRun
   = RunOnce        -- ^ @"once"@, before the first frame
   | RunEveryFrame  -- ^ @"every-frame"@
   | RunAtExit      -- ^ @"at-exit"@, after the last frame
   deriving (Eq, Show, Generic)

showRun :: PipelineRun -> Text
showRun = \case
   RunOnce       -> "once"
   RunEveryFrame -> "every-frame"
   RunAtExit     -> "at-exit"

parseRun :: Text -> Either Text PipelineRun
parseRun = \case
   "once"        -> Right RunOnce
   "every-frame" -> Right RunEveryFrame
   "at-exit"     -> Right RunAtExit
   other         -> Left ("unknown run `" <> other <> "`, expected once, every-frame or at-exit")

-- | @[app.stop]@: without it, the program runs until it is stopped from outside.
newtype StopConfig = StopConfig
   { frames :: Maybe Int  -- ^ stop after this many frames, e.g. in tests
   }
   deriving (Eq, Show, Generic)

stopConfigCodec :: Toml.Key -> TomlCodec StopConfig
stopConfigCodec key =
   let framesCodec = optionalWhen (Toml.KeyNotFound "frames") (Toml.int "frames")
       tableCodec = StopConfig <$> framesCodec .= (.frames)
       noStop = StopConfig { frames = Nothing }
   in Toml.dimap Just (fromMaybe noStop) (optionalTable tableCodec key)

-- | @[app.resources]@, e.g. @Gravity = { g = 1 }@; empty when missing.
resourcesCodec :: Toml.Key -> TomlCodec (M.Map Text (M.Map Text ConfigValue))
resourcesCodec key =
   let fieldsCodec = Toml.tableMap Toml._KeyText (Toml.match configValueBiMap)
       tableCodec = Toml.tableMap Toml._KeyText fieldsCodec key
   in Toml.dimap Just (fromMaybe M.empty) (optionalWhen (Toml.TableNotFound key) tableCodec)

-- | The value of a field of a resource.
data ConfigValue
   = ConfigInteger Integer
   | ConfigDouble Double
   | ConfigBool Bool
   deriving (Eq, Show, Generic)

configValueBiMap :: Toml.TomlBiMap ConfigValue Toml.AnyValue
configValueBiMap = Toml.BiMap
   { forward  = Right . anyValueOf
   , backward = configValueOf
   }

anyValueOf :: ConfigValue -> Toml.AnyValue
anyValueOf = \case
   ConfigInteger whole   -> Toml.AnyValue (Toml.Integer whole)
   ConfigDouble fraction -> Toml.AnyValue (Toml.Double fraction)
   ConfigBool truth      -> Toml.AnyValue (Toml.Bool truth)

configValueOf :: Toml.AnyValue -> Either Toml.TomlBiMapError ConfigValue
configValueOf (Toml.AnyValue value) = case value of
   Toml.Integer whole   -> Right (ConfigInteger whole)
   Toml.Double fraction -> Right (ConfigDouble fraction)
   Toml.Bool truth      -> Right (ConfigBool truth)
   _                    -> Left (Toml.ArbitraryError "a field of a resource is a number or a boolean")

-- | A table that may be missing.
optionalTable :: TomlCodec a -> Toml.Key -> TomlCodec (Maybe a)
optionalTable codec key = optionalWhen (Toml.TableNotFound key) (Toml.table codec key)

-- | A value that may be missing, which the codec reports with this error.
--   'Toml.dioptional' takes any mistake inside the value for a missing one;
--   this reports it.
optionalWhen :: Toml.TomlDecodeError -> TomlCodec a -> TomlCodec (Maybe a)
optionalWhen missing codec = Toml.Codec
   { codecRead = \toml -> case Toml.codecRead codec toml of
        Failure [found] | found == missing -> Success Nothing
        result                             -> Just <$> result
   , codecWrite = \case
        Nothing    -> pure Nothing
        Just value -> Just <$> Toml.codecWrite codec value
   }
