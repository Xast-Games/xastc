{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-unused-matches #-}
module Xast.SemAnalyzer.Desugar where

import qualified Data.Text as T
import qualified Xast.Utils.List as L

import Control.Monad (forM)

import Data.Function (on)
import Data.List (sortOn, groupBy)
import Data.Maybe (fromMaybe)

import Xast.AST
import Xast.SemAnalyzer.Exhaustive (checkClausesExhaustive)
import Xast.SemAnalyzer.Monad
import Xast.SemAnalyzer.Unify (freshLocalId)
import Xast.Utils.Generic ((|>))

-- #### Desugaring ####

desugarProgram :: Program Typed -> SemAnalyzer (Program Desugared)
desugarProgram program = do
   let nonImplStmts = [desugaredInfo <$> stmt | stmt <- program.stmts, isNotImpl stmt]

   -- Functions
   let functionImpls = [funcImpl | StmtFunc (FnImpl funcImpl) <- program.stmts]
   let fnGroups =
         groupBy ((==) `on` (.name))
            $ sortOn (.name) functionImpls
   desugaredFns <- forM fnGroups desugarFn

   -- Systems
   let systemImpls = [systemImpl | StmtSystem (SysImpl systemImpl) <- program.stmts]
   let sysGroups =
         groupBy ((==) `on` (.name))
            $ sortOn (.name) systemImpls
   desugaredSystems <- forM sysGroups desugarSys

   -- Combine stmts
   let combinedStmts = nonImplStmts
         <> fmap (StmtFunc . FnImpl) desugaredFns
         <> fmap (StmtSystem . SysImpl) desugaredSystems

   return $ Program
      program.moduleDef
      program.imports
      combinedStmts
      program.src

-- | A clause of a function as a row of patterns, one per parameter.
functionRow :: FuncImpl Typed -> Located [Pattern Typed]
functionRow impl = Located { location = impl.location, node = impl.args }

-- | The patterns of a system clause in parameter order: every entity's components, then @with@.
flattenClause :: SystemImpl Typed -> [Pattern Typed]
flattenClause impl =
   let entityPatterns = L.forFlat impl.entities $ \(EntityPattern bindings) ->
         map (.pat) bindings
       withPatterns = fromMaybe [] impl.with
   in entityPatterns ++ withPatterns

-- | A clause of a system as a row of patterns, one per parameter.
systemRow :: SystemImpl Typed -> Located [Pattern Typed]
systemRow impl = Located { location = impl.location, node = flattenClause impl }

desugarFn :: [FuncImpl Typed] -> SemAnalyzer (FuncImpl Desugared)
desugarFn group = do
   let fstImpl = head group
   let argTypes = map ((.ty) . patAnnotation) fstImpl.args

   isExhaustive <- checkClausesExhaustive fstImpl.location argTypes (map functionRow group)

   -- Tuple patterns and bodies
   let tupleAnn clauseLocation = DesugaredInfo {location = clauseLocation, res = Nothing, ty = TyTuple argTypes}
   let patBodies = L.forEach group $ \impl ->
         ( PatTuple (tupleAnn impl.location) $ map (fmap desugaredInfo) impl.args
         , fmap desugaredInfo impl.body
         )

   -- Define args names
   let argsCount = length fstImpl.args
   args <- forM [0..argsCount] $ const freshParam
   let (ids, names) = unzip args
   let typedArgs = zip3 ids names argTypes

   -- Base expression
   let baseExpr = ExpTuple (tupleAnn fstImpl.location) $ L.forEach typedArgs $ \(localId, name, ty) ->
         ExpVar DesugaredInfo {location = fstImpl.location, res = Just (ResLocal localId), ty = ty} Nothing name

   -- Generate match
   let matchExpr = Match baseExpr (map (uncurry MatchWing) patBodies) isExhaustive
   let retType = (patBodies |> head |> snd |> exprAnnotation).ty

   -- Construct new func impl
   return $ FuncImpl
      fstImpl.location
      fstImpl.name
      (map fst patBodies)
      (ExpMatch DesugaredInfo {location = fstImpl.location, res = Nothing, ty = retType} matchExpr)

desugarSys :: [SystemImpl Typed] -> SemAnalyzer (SystemImpl Desugared)
desugarSys group = do
   let fstImpl = head group

   let entityTypes = L.forFlat fstImpl.entities $ \(EntityPattern bindings) ->
         bindings |> map (\binding -> binding.pat |> patAnnotation |> (.ty))
   let withTypes = maybe [] (map ((.ty) . patAnnotation)) fstImpl.with
   let argTypes = entityTypes ++ withTypes

   isExhaustive <- checkClausesExhaustive fstImpl.location argTypes (map systemRow group)

   -- Tuple patterns and bodies
   let tupleAnn clauseLocation = DesugaredInfo {location = clauseLocation, res = Nothing, ty = TyTuple argTypes}
   let patBodies = L.forEach group $ \impl ->
         ( PatTuple (tupleAnn impl.location) $ map (fmap desugaredInfo) (flattenClause impl)
         , fmap desugaredInfo impl.body
         )

   -- Define param names, one per flattened position
   args <- forM argTypes $ const freshParam
   let typedArgs = zipWith (\(localId, name) ty -> (localId, name, ty)) args argTypes

   -- Base expression
   let baseExpr = ExpTuple (tupleAnn fstImpl.location) $ L.forEach typedArgs $ \(localId, name, ty) ->
         ExpVar DesugaredInfo {location = fstImpl.location, res = Just (ResLocal localId), ty = ty} Nothing name

   -- Generate match
   let matchExpr = Match baseExpr (map (uncurry MatchWing) patBodies) isExhaustive
   let retType = (patBodies |> head |> snd |> exprAnnotation).ty

   -- Rebuild the entity/with shape from `fstImpl`, substituting each
   -- component's pattern with its freshly named param.
   let (entityArgs, withArgs) = splitAt (length entityTypes) typedArgs

   let mkVar (localId, name, ty) = PatVar (DesugaredInfo {location = fstImpl.location, res = Just (ResLocal localId), ty = ty}) name

   let rebuildEntities _ [] = []
       rebuildEntities available (EntityPattern bindings : rest) =
         let (used, remaining) = splitAt (length bindings) available
             newBindings = zipWith
                  (\arg binding -> EntPatBinding (mkVar arg) binding.access)
                  used bindings
         in EntityPattern newBindings : rebuildEntities remaining rest

   let newEntities = rebuildEntities entityArgs fstImpl.entities
   let newWith = fmap (const (map mkVar withArgs)) fstImpl.with

   -- Construct new system impl
   return $ SystemImpl
      fstImpl.location
      fstImpl.name
      newEntities
      newWith
      (ExpMatch DesugaredInfo {location = fstImpl.location, res = Nothing, ty = retType} matchExpr)

freshParam :: SemAnalyzer (LocalId, Ident)
freshParam = do
   localId@(LocalId idNumber) <- freshLocalId
   return (localId, Ident ("p_" <> T.pack (show idNumber)))

isNotImpl :: Stmt a -> Bool
isNotImpl (StmtFunc (FnImpl _)) = False
isNotImpl (StmtSystem (SysImpl _)) = False
isNotImpl _ = True
