{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
module Xast.App where

import qualified Data.Map as M
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Xast.Utils.List as L

import Data.Either (partitionEithers)
import Data.List (find)
import Data.Text (Text)

import Xast.AST
import Xast.Config (AppConfig (..), ConfigValue (..), PipelineConfig (..), PipelineRun (..), StopConfig (..))
import Xast.Error.Types (AppError (..))
import Xast.Lowerer.Types (KirCtor (..), KirFieldDef (..), KirName (..), KirTypeDef (..))
import Xast.Utils.Generic ((|>))

-- | The @[app]@ table, checked against the program.
data App = App
   { pipelines :: [AppPipeline]  -- ^ in the order of the file
   , frames    :: Maybe Int      -- ^ stop after this many frames
   , resources :: [AppResource]  -- ^ created before the first pipeline
   }
   deriving Show

data AppPipeline = AppPipeline
   { run     :: PipelineRun
   , systems :: [KirName]  -- ^ in the order they run
   }
   deriving Show

-- | A singleton created at the start.
data AppResource = AppResource
   { typeName :: KirName
   , fields   :: [AppField]  -- ^ in the order of the type; none for a type without data
   }
   deriving Show

data AppField = AppField
   { name  :: FieldName
   , value :: AppValue
   }
   deriving Show

data AppValue
   = AppInteger Integer
   | AppDouble Double
   | AppCtor CtorName  -- ^ e.g. @Std_Bool_Bool_True@
   deriving Show

-- | What the program declares that @[app]@ may name.
data AppScope = AppScope
   { systems    :: [Declared]     -- ^ the systems of the project's own modules
   , modules    :: [Module]       -- ^ the project's own modules
   , typeDefs   :: [KirTypeDef]   -- ^ after erasure: the types that have data
   , singletons :: [KirName]      -- ^ the singletons that are created, with data or without
   , declaredSingletons :: [Declared]  -- ^ every @@Singleton type of the project, used or not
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

-- | The @@Singleton types of the modules, from their definitions.
declaredSingletonTypes :: [Module] -> [Program a] -> [Declared]
declaredSingletonTypes modules programs =
   L.forFlat (filter (\program -> program.moduleDef.name `elem` modules) programs) $ \program ->
      L.forMaybe program.stmts $ \case
         StmtTypeDef typeDef | ModSingleton `elem` typeDef.modifiers ->
            Just Declared { module' = program.moduleDef.name, name = typeDef.name }
         _ -> Nothing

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
       (resourceErrors, resources) = partitionEithers (map (resolveResource scope) (M.toList config.resources))
       scheduled = concatMap (.systems) pipelines
       errors = concat pipelineErrors ++ scheduleErrors scope scheduled ++ concat resourceErrors
   in if null errors
      then Right App { pipelines = pipelines, frames = config.stop.frames, resources = resources }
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

-- | A @@Singleton@ type of the project and the values of all its fields.
resolveResource :: AppScope -> (Text, M.Map Text ConfigValue) -> Either [AppError] AppResource
resolveResource scope (written, given) =
   let candidates = scope.modules
         |> map (\module' -> KirName (namespacedName module' (Ident written)))
         |> filter (`elem` scope.singletons)
       declared = filter (\singleton -> singleton.name.inner == written) scope.declaredSingletons
   in case (candidates, declared) of
      ([typeName], _) -> resourceFields scope written typeName given
      ([], [])        -> Left [AppUnknownResource written]
      ([], _)         -> Left [AppUnusedResource written]
      (several, _)    -> Left [AppAmbiguousResource written (modulesOf scope written several)]

modulesOf :: AppScope -> Text -> [KirName] -> [Module]
modulesOf scope written names =
   filter (\module' -> KirName (namespacedName module' (Ident written)) `elem` names) scope.modules

-- | The fields of a resource, in the order of its type. A zero-sized one has none.
resourceFields :: AppScope -> Text -> KirName -> M.Map Text ConfigValue -> Either [AppError] AppResource
resourceFields scope written typeName given =
   let declaredFields = case find (\typeDef -> typeDef.name == typeName) scope.typeDefs of
         Just typeDef -> concatMap (.fields) typeDef.ctors
         Nothing      -> []
       declaredNames = S.fromList (map (.name.inner) declaredFields)
       unknown = L.forMaybe (M.keys given) $ \field ->
         if field `S.member` declaredNames then Nothing else Just (AppUnknownField written field)
       (fieldErrors, fields) = partitionEithers (map (resourceField written given) declaredFields)
       errors = unknown ++ fieldErrors
   in if null errors
      then Right AppResource { typeName = typeName, fields = fields }
      else Left errors

resourceField :: Text -> M.Map Text ConfigValue -> KirFieldDef -> Either AppError AppField
resourceField written given field = case M.lookup field.name.inner given of
   Nothing    -> Left (AppMissingField written field.name.inner)
   Just value -> case fieldValue field.ty value of
      Right converted -> Right AppField { name = field.name, value = converted }
      Left expected   -> Left (AppFieldValue written field.name.inner expected)

-- | A value of xast.toml as a value of the field's type, or what the type expects.
fieldValue :: Type -> ConfigValue -> Either String AppValue
fieldValue fieldType value = case (fieldKind fieldType, value) of
   (IntegerField, ConfigInteger integer) -> Right (AppInteger integer)
   (FloatingField, ConfigInteger integer) -> Right (AppDouble (fromInteger integer))
   (FloatingField, ConfigDouble double)   -> Right (AppDouble double)
   (BoolField boolType, ConfigBool bool)  -> Right (AppCtor (boolCtorName boolType bool))
   (IntegerField, _)  -> Left "an integer"
   (FloatingField, _) -> Left "a number"
   (BoolField _, _)   -> Left "true or false"
   (OtherField, _)    -> Left ("a number or a boolean, as fields of type `" <> typename fieldType <> "` cannot be given in xast.toml yet")

-- | The kind of value a field takes in xast.toml.
data FieldKind
   = IntegerField
   | FloatingField
   | BoolField Text  -- ^ the mangled Bool type, e.g. @Std_Bool_Bool@
   | OtherField

fieldKind :: Type -> FieldKind
fieldKind = \case
   TyCon qualified
      | qualified.name `elem` [Ident "Float", Ident "Double"] -> FloatingField
      | qualified.name `elem` numberTypeNames                 -> IntegerField
      | qualified.name.inner == boolTypeName                  -> BoolField qualified.name.inner
   _ -> OtherField

-- | Std.Bool.Bool after lowering.
boolTypeName :: Text
boolTypeName = namespacedName (Module [Ident "Std", Ident "Bool"]) (Ident "Bool")

-- | E.g. @Std_Bool_Bool_True@.
boolCtorName :: Text -> Bool -> CtorName
boolCtorName boolType bool =
   let ctor = if bool then "True" else "False"
   in Ident (boolType <> "_" <> ctor)
