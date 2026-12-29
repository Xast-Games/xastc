{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
module Xast.App where

import qualified Data.Map as M
import qualified Data.Text as T
import qualified Xast.Utils.List as L

import Data.Either (partitionEithers)
import Data.Text (Text)

import Xast.AST
import Xast.Config (AppConfig (..), PipelineConfig (..), PipelineRun (..), StopConfig (..))
import Xast.Error.Types (AppError (..))
import Xast.Lowerer.Types (KirName (..))

-- | The @[app]@ table, checked against the program.
data App = App
   { pipelines :: [AppPipeline]  -- ^ in the order of the file
   , frames    :: Maybe Int      -- ^ stop after this many frames
   }
   deriving Show

data AppPipeline = AppPipeline
   { run     :: PipelineRun
   , systems :: [KirName]  -- ^ in the order they run
   }
   deriving Show

-- | What the program declares that @[app]@ may name.
data AppScope = AppScope
   { systems :: [Declared]  -- ^ the systems of the project's own modules
   }

-- | A name declared in a module, e.g. system @Move@ of @Main@.
data Declared = Declared
   { module' :: Module
   , name    :: Ident
   }
   deriving (Eq, Show)

-- | E.g. @Main_Move@.
declaredKirName :: Declared -> KirName
declaredKirName declared = KirName (namespacedName declared.module' declared.name)

-- | E.g. @Main.Move@.
declaredText :: Declared -> Text
declaredText declared = T.pack (show declared.module') <> "." <> declared.name.inner

-- | The systems of the modules, from their definitions.
declaredSystems :: [Module] -> [Program a] -> [Declared]
declaredSystems modules programs =
   L.forFlat (filter (\program -> program.moduleDef.name `elem` modules) programs) $ \program ->
      L.forMaybe program.stmts $ \case
         StmtSystem (SysDef systemDef) -> Just Declared { module' = program.moduleDef.name, name = systemDef.name }
         _                             -> Nothing

resolveApp :: AppScope -> AppConfig -> Either [AppError] App
resolveApp scope config =
   let (pipelineErrors, pipelines) = partitionEithers (map (resolvePipeline scope) config.pipelines)
       scheduled = concatMap (.systems) pipelines
       errors = concat pipelineErrors ++ scheduleErrors scope scheduled
   in if null errors
      then Right App { pipelines = pipelines, frames = config.stop.frames }
      else Left errors

resolvePipeline :: AppScope -> PipelineConfig -> Either [AppError] AppPipeline
resolvePipeline scope pipeline =
   let (errors, systems) = partitionEithers (map (resolveSystem scope) pipeline.systems)
   in if null errors
      then Right AppPipeline { run = pipeline.run, systems = systems }
      else Left errors

-- | A system named alone, e.g. @Move@, or with its module, e.g. @Main.Move@.
resolveSystem :: AppScope -> Text -> Either AppError KirName
resolveSystem scope written =
   let matching = filter (namedBy written) scope.systems
   in case matching of
      [declared] -> Right (declaredKirName declared)
      []         -> Left (AppUnknownSystem written)
      several    -> Left (AppAmbiguousSystem written (map (.module') several))

namedBy :: Text -> Declared -> Bool
namedBy written declared = written == declared.name.inner || written == declaredText declared

-- | Every system of the project runs, and only once.
scheduleErrors :: AppScope -> [KirName] -> [AppError]
scheduleErrors scope scheduled =
   let counts = M.fromListWith (+) [ (name, 1 :: Int) | name <- scheduled ]
   in L.forMaybe scope.systems $ \declared ->
      case M.findWithDefault 0 (declaredKirName declared) counts of
         0 -> Just (AppSystemNotScheduled (declaredText declared))
         1 -> Nothing
         _ -> Just (AppSystemScheduledTwice (declaredText declared))
