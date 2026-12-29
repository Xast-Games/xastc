{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
module Xast.App where

import qualified Data.Map as M
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Xast.Utils.List as L

import Control.Monad (mfilter)

import Data.Either (partitionEithers)
import Data.Maybe (catMaybes, listToMaybe)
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

-- | What the program declares that @[app]@ runs.
data AppScope = AppScope
   { systems :: [Declared]  -- ^ the systems of the project's own modules, in the order they run
   }

-- | A system declared in a module, e.g. @Move@ of @Main@.
data Declared = Declared
   { module'  :: Module
   , name     :: Ident
   , pipeline :: Maybe Ident  -- ^ from @Pipeline; without it, the default pipeline
   }
   deriving (Eq, Show)

-- | E.g. @Main_Move@.
declaredKirName :: Declared -> KirName
declaredKirName declared = KirName (namespacedName declared.module' declared.name)

-- | E.g. @Main.Move@.
declaredText :: Declared -> Text
declaredText declared = T.pack (show declared.module') <> "." <> declared.name.inner

-- | The systems of the modules in the order they run: a module after the ones
--   it imports, otherwise in the order given, and in a module as written.
declaredSystems :: [Module] -> [Program a] -> [Declared]
declaredSystems modules programs =
   L.forFlat (moduleOrder modules programs) $ \program ->
      L.forMaybe program.stmts $ \case
         StmtSystem (SysDef systemDef) -> Just Declared
            { module'  = program.moduleDef.name
            , name     = systemDef.name
            , pipeline = systemPipeline systemDef
            }
         _ -> Nothing

-- | The pipeline a system names with @Pipeline.
systemPipeline :: SystemDef -> Maybe Ident
systemPipeline systemDef = listToMaybe [ name | ModPipeline name <- systemDef.modifiers ]

-- | The programs of the modules, each after the ones of them it imports.
moduleOrder :: [Module] -> [Program a] -> [Program a]
moduleOrder modules programs =
   let byModule = M.fromList
         [ (program.moduleDef.name, program)
         | program <- programs
         , program.moduleDef.name `elem` modules
         ]
       (_, ordered) = foldl (visitModule byModule) (S.empty, []) modules
   in ordered

-- | Adds a module after the modules it imports, unless it is added already.
visitModule
   :: M.Map Module (Program a)
   -> (S.Set Module, [Program a])  -- ^ the modules visited, and the programs in order
   -> Module
   -> (S.Set Module, [Program a])
visitModule byModule (visited, ordered) module'
   | module' `S.member` visited = (visited, ordered)
   | otherwise = case M.lookup module' byModule of
      Nothing      -> (visited, ordered)
      Just program ->
         let imported = map (.node.importModule) program.imports
             (visitedAfter, orderedAfter) = foldl (visitModule byModule) (S.insert module' visited, ordered) imported
         in (visitedAfter, orderedAfter ++ [program])

resolveApp :: AppScope -> AppConfig -> Either [AppError] App
resolveApp scope config =
   let names = map (.name) config.pipelines
       declaredTwice = [ AppPipelineDeclaredTwice name | name <- repeated names ]
       defaultErrors = [ AppUnknownDefaultPipeline name | Just name <- [config.defaultPipeline], name `notElem` names ]
       knownDefault = mfilter (`elem` names) config.defaultPipeline
       placements = map (placeSystem names config.defaultPipeline knownDefault) scope.systems
       (systemErrors, placed) = partitionEithers (catMaybes placements)
       pipelines = L.forEach config.pipelines $ \pipeline -> AppPipeline
         { run     = pipeline.run
         , systems = [ declaredKirName declared | (name, declared) <- placed, name == pipeline.name ]
         }
       errors = declaredTwice ++ defaultErrors ++ systemErrors
   in if null errors
      then Right App { pipelines = pipelines, frames = config.stop.frames }
      else Left errors

-- | The pipeline of a system; nothing for a system in an unknown default
--   pipeline, which is reported once for all of them.
placeSystem
   :: [Text]      -- ^ the pipelines of @[app]@
   -> Maybe Text  -- ^ the default pipeline, as written
   -> Maybe Text  -- ^ the default pipeline, if it is one of them
   -> Declared
   -> Maybe (Either AppError (Text, Declared))
placeSystem names writtenDefault knownDefault declared = case declared.pipeline of
   Just named
      | named.inner `elem` names -> Just (Right (named.inner, declared))
      | otherwise                -> Just (Left (AppUnknownPipeline (declaredText declared) named.inner))
   Nothing -> case (knownDefault, writtenDefault) of
      (Just name, _) -> Just (Right (name, declared))
      (_, Just _)    -> Nothing
      _              -> Just (Left (AppNoPipeline (declaredText declared)))

-- | The names written more than once, each once.
repeated :: [Text] -> [Text]
repeated names =
   let counts = M.fromListWith (+) [ (name, 1 :: Int) | name <- names ]
   in M.keys (M.filter (> 1) counts)
