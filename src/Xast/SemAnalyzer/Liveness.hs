{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RecordWildCards #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Avoid lambda" #-}
module Xast.SemAnalyzer.Liveness where

import qualified Data.Map as M
import qualified Data.Set as S

import Control.Monad (foldM)
import Control.Monad.Reader (MonadReader (ask, local), asks, runReaderT)
import Control.Monad.State (MonadTrans (lift))

import Data.Maybe (fromMaybe, listToMaybe)

import Xast.AST
import Xast.Error.Types (SemError (..))
import Xast.SemAnalyzer.Monad (SemAnalyzer, errSem)
import Xast.SemAnalyzer.Ownership (copyRequirement)
import Xast.SemAnalyzer.OwnershipTable

analyzeLiveness :: Program Desugared -> SemAnalyzer (Program LivenessAnalyzed)
analyzeLiveness program = do
   let definitions = M.fromList
         [ (definition.name, definition)
         | StmtFunc (FnDef definition) <- program.stmts
         ]
   stmts' <- mapM (analyzeStmt definitions) program.stmts

   return Program
      { moduleDef = program.moduleDef
      , imports   = program.imports
      , stmts     = stmts'
      , src       = program.src
      }

analyzeStmt
   :: M.Map FunctionName FuncDef
   -> Stmt Desugared
   -> SemAnalyzer (Stmt LivenessAnalyzed)
analyzeStmt definitions = \case
   StmtFunc (FnImpl impl) -> do
      let marks = maybe [] (map (.node.mark) . (.args)) (M.lookup impl.name definitions)
      impl' <- analyzeFunction marks impl
      return (StmtFunc (FnImpl impl'))

   -- Systems are not analyzed yet
   other -> pure (fmap (livenessInfo Nothing) other)

analyzeFunction
   :: [Mark]
   -> FuncImpl Desugared
   -> SemAnalyzer (FuncImpl LivenessAnalyzed)
analyzeFunction marks impl = do
   let env = WalkEnv
         { notOwned       = borrowedParameters marks impl.body
         , lambdaCaptures = M.empty
         }
   (_, body') <- runReaderT (analyzeExpr (Handed Returned) M.empty impl.body) env

   return FuncImpl
      { location = impl.location
      , name     = impl.name
      , args     = map (fmap (livenessInfo Nothing)) impl.args
      , body     = body'
      }

-- | The parameters of a desugared function are the variables of the tuple
--   that its body matches on, in the order of the declaration.
borrowedParameters :: [Mark] -> Expr Desugared -> S.Set VarName
borrowedParameters marks body = S.fromList
   [ name
   | (ExpVar { name }, Read) <- zip (parameterVariables body) marks
   ]

parameterVariables :: Expr Desugared -> [Expr Desugared]
parameterVariables = \case
   ExpMatch { match } -> scrutineeParts match.baseExpr
   _                  -> []

analyzeExpr
   :: Usage
   -> Needed
   -> Expr Desugared
   -> Walk (Needed, Expr LivenessAnalyzed)
analyzeExpr usage neededAfter expr = case expr of
   ExpVar { info, bind, name }
      | isLocal info.res -> analyzePath usage S.empty neededAfter expr
      | otherwise -> pure
         ( neededAfter
         , ExpVar { info = livenessInfo Nothing info, ..}
         )

   ExpVarGetter { info, base, getter } -> case placeOf expr of
      Just _  -> analyzePath usage S.empty neededAfter expr
      Nothing -> do
         -- a field of a value that has no name
         (needed, base') <- analyzeExpr ReadOnly neededAfter base
         return (needed, ExpVarGetter { info = livenessInfo Nothing info, base = base', getter })

   ExpApp {} -> do
      let (callee, applications) = applicationSpineInfos expr
      let usages = applicationUsages callee (map snd applications)
      analyzeCall neededAfter callee applications usages

   ExpTuple { info, elements } -> do
      let elementsAsStored = map (Handed Stored,) elements
      (needed, elements') <- analyzeEach neededAfter elementsAsStored

      return
         ( needed
         , ExpTuple
            { info = livenessInfo Nothing info
            , elements = elements'
            }
         )

   ExpList { info, elements } -> do
      let elementsAsStored = map (Handed Stored,) elements
      (needed, elements') <- analyzeEach neededAfter elementsAsStored

      return
         ( needed
         , ExpList
            { info = livenessInfo Nothing info
            , elements = elements'
            }
         )

   ExpRecConstruct { info, construct } -> do
      let values = map (.value) construct.assigns
      let valuesAsStored = map (Handed Stored,) values
      (needed, values') <- analyzeEach neededAfter valuesAsStored
      let appendValue assign value' = RecAssign
            { name = assign.name
            , value = value'
            }
      let assigns' = zipWith appendValue construct.assigns values'

      return
         ( needed
         , ExpRecConstruct
            { info = livenessInfo Nothing info
            , construct = RecConstruct
               { bind = construct.bind
               , con = construct.con
               , assigns = assigns'
               }
            }
         )

   ExpLetIn { info, letIn } -> do
      known <- asks (.lambdaCaptures)
      let withLambdas env = env { lambdaCaptures = lambdaBindings known letIn.bindings }
      (neededInBody, body') <- local withLambdas (analyzeExpr usage neededAfter letIn.bindExpr)
      (needed, bindings')   <- local withLambdas (analyzeBindings neededInBody letIn.bindings)

      return
         ( needed
         , ExpLetIn
            { info = livenessInfo Nothing info
            , letIn = LetIn
               { bindExpr = body'
               , bindings = bindings'
               }
            }
         )

   ExpIfThen { info, ifThenElse } -> do
      (neededThen, then') <- analyzeExpr usage neededAfter ifThenElse.thenExpr
      (neededElse, else') <- analyzeExpr usage neededAfter ifThenElse.elseExpr
      let merged = M.unionWith min neededThen neededElse
      (needed, cond') <- analyzeExpr ReadOnly merged ifThenElse.ifExpr

      return
         ( needed
         , ExpIfThen
            { info = livenessInfo Nothing info
            , ifThenElse = IfThenElse
               { ifExpr = cond'
               , thenExpr = then'
               , elseExpr = else'
               }
            }
         )

   ExpMatch { info, match } -> do
      (needed, match') <- analyzeMatchExpr usage neededAfter match

      return
         ( needed
         , ExpMatch
            { info = livenessInfo Nothing info
            , match = match'
            }
         )

   ExpLambda { info, lambda } -> do
      let parameterNames = concatMap (patternNames . (.pat)) lambda.args
      let readParameters = concatMap (patternNames . (.pat)) (filter ((== Read) . (.mark)) lambda.args)
      let borrowedInside = S.union (S.fromList readParameters) (capturedNames lambda)

      (neededInBody, body') <- local (borrowing borrowedInside) (analyzeExpr (Handed Returned) M.empty lambda.body)

      let captured = withoutRoots (S.fromList parameterNames) neededInBody
      let lambda' = Lambda
            { args = map (fmap (livenessInfo Nothing)) lambda.args
            , body = body'
            }

      return
         ( M.unionWith min neededAfter captured
         , ExpLambda
            { info = livenessInfo Nothing info
            , lambda = lambda'
            }
         )

   ExpLit {} -> pure (neededAfter, fmap (livenessInfo Nothing) expr)
   ExpCon {} -> pure (neededAfter, fmap (livenessInfo Nothing) expr)

   ExpRecUpdate { info, update } -> do
      let updatedFields = S.fromList [assign.name.node | assign <- update.assigns]
      let valuesAsStored = map ((Handed Stored,) . (.value)) update.assigns

      -- The new record is built after its values, from what the base still holds
      (neededWithoutValues, base') <- analyzeRestOf updatedFields neededAfter update.base
      (needed, values') <- analyzeEach neededWithoutValues valuesAsStored
      let appendValue assign value' = RecAssign { name = assign.name, value = value' }

      return
         ( needed
         , ExpRecUpdate
            { info = livenessInfo Nothing info
            , update = RecUpdate
               { base = base'
               , assigns = zipWith appendValue update.assigns values'
               }
            }
         )

analyzeMatchExpr
   :: Usage
   -> Needed
   -> Match Desugared
   -> Walk (Needed, Match LivenessAnalyzed)
analyzeMatchExpr usage neededAfter match = do
   let parts      = scrutineeParts match.baseExpr
   let arity      = length parts
   let armColumns = map (patternColumns arity . (.pat)) match.matches
   let columns    = foldr (zipWith (:)) (replicate arity []) armColumns

   borrowed <- mapM isBorrowed parts

   let scrutineeUsages = zipWith partUsage borrowed columns
   let borrowedByArm = map (borrowedNames borrowed) armColumns
   let armsWithBorrowed = zip borrowedByArm match.matches

   (neededByArms, matches') <- analyzeMatches usage neededAfter armsWithBorrowed
   (needed, base') <- analyzeScrutinee scrutineeUsages neededByArms match.baseExpr

   return
      ( needed
      , Match
         { baseExpr = base'
         , matches = matches'
         , exhaustive = match.exhaustive
         }
      )

borrowedNames
   :: [Bool]       -- ^ for each scrutinee part, whether it is borrowed
   -> [Pattern a]  -- ^ the arm's pattern for each part
   -> S.Set VarName
borrowedNames borrowed armPatterns = S.fromList $ concat
   [ patternNames pattern
   | (isBorrowedPart, pattern) <- zip borrowed armPatterns
   , isBorrowedPart
   ]

partUsage :: Bool -> [Pattern Desugared] -> Usage
partUsage borrowed patterns
   | borrowed                                 = ReadOnly
   | not (all (null . patternNames) patterns) = Handed Rebound
   | otherwise                                = ReadOnly

scrutineeParts :: Expr a -> [Expr a]
scrutineeParts = \case
   ExpTuple { elements } -> elements
   other                 -> [other]

patternColumns :: Int -> Pattern a -> [Pattern a]
patternColumns width = \case
   PatTuple { elements } | length elements == width -> elements
   other                                            -> replicate width other

isBorrowed :: Expr Desugared -> Walk Bool
isBorrowed = \case
   ExpVar { info, name } | isLocal info.res -> 
      asks (S.member name . (.notOwned))
   ExpVarGetter { base } -> 
      isBorrowed base
   _ -> 
      pure False

analyzeMatches
   :: Usage
   -> Needed
   -> [(S.Set VarName, MatchWing Desugared)]  -- ^ each arm with the names it borrows
   -> Walk (Needed, [MatchWing LivenessAnalyzed])
analyzeMatches usage neededAfter matches = do
   results <- mapM (uncurry (analyzeMatch usage neededAfter)) matches
   let needed = M.unionsWith min (neededAfter : map fst results)
   return (needed, map snd results)

analyzeMatch
   :: Usage
   -> Needed
   -> S.Set VarName
   -> MatchWing Desugared
   -> Walk (Needed, MatchWing LivenessAnalyzed)
analyzeMatch usage neededAfter armBorrowed match = do
   let boundNames = S.fromList (patternNames match.pat)
   let afterBody  = withoutRoots boundNames neededAfter

   (needed, body') <- local (borrowing armBorrowed) (analyzeExpr usage afterBody match.body)

   let match' = MatchWing
         { pat  = fmap (livenessInfo Nothing) match.pat
         , body = body'
         }

   return (needed, match')

borrowing :: S.Set VarName -> WalkEnv -> WalkEnv
borrowing names env = env { notOwned = S.union names env.notOwned }

analyzeScrutinee
   :: [Usage]
   -> Needed
   -> Expr Desugared
   -> Walk (Needed, Expr LivenessAnalyzed)
analyzeScrutinee usages neededAfter = \case
   ExpTuple { info, elements } -> do
      (needed, elements') <- analyzeEach neededAfter (zip usages elements)
      return
         ( needed
         , ExpTuple
            { info = livenessInfo Nothing info
            , elements = elements'
            }
         )

   other -> analyzeExpr (fromMaybe ReadOnly (listToMaybe usages)) neededAfter other

analyzeBindings
   :: Needed
   -> [Let Desugared]
   -> Walk (Needed, [Let LivenessAnalyzed])
analyzeBindings neededAfter bindings =
   foldM analyzeBinding (neededAfter, []) (reverse bindings)

analyzeBinding
   :: (Needed, [Let LivenessAnalyzed])
   -> Let Desugared
   -> Walk (Needed, [Let LivenessAnalyzed])
analyzeBinding (needed, done) binding = do
   let boundNames = S.fromList (patternNames binding.pat)
   let afterValue = withoutRoots boundNames needed
   let usage =
         if null boundNames then
            ReadOnly
         else
            Handed Rebound

   (needed', value') <- analyzeExpr usage afterValue binding.value

   let binding' = Let
         { pat   = fmap (livenessInfo Nothing) binding.pat
         , value = value'
         }

   return (needed', binding' : done)

analyzeCall
   :: Needed
   -> Expr Desugared
   -> [(Desugared, Expr Desugared)]
   -> [Usage]
   -> Walk (Needed, Expr LivenessAnalyzed)
analyzeCall neededAfter callee applications usages
   -- a partial application only reads its arguments
   | length applications < length usages
   , all isReadOnly (take (length applications) usages) =
      analyzeCall neededAfter callee applications (take (length applications) usages)

   | length applications < length usages = do
      lift $ errSem SENotImplemented
         { location = (exprAnnotation callee).location
         , feature  = "partial application of a parameter marked with `*` in the ownership analysis"
         }
      analyzeCall neededAfter callee applications (replicate (length applications) ReadOnly)

   -- the `()` of `f ()`, a call of a function without parameters, is only read
   | null usages, [_] <- applications =
      analyzeCall neededAfter callee applications [ReadOnly]

   | length applications > length usages = do
      lift $ errSem SENotImplemented
         { location = (exprAnnotation callee).location
         , feature  = "a function that returns a function, in the ownership analysis"
         }
      analyzeCall neededAfter callee applications (map (const ReadOnly) applications)

   | otherwise = do
      let args = map snd applications
      let argUsages = zip usages args
      (neededBefore, args') <- analyzeEach neededAfter argUsages
      (neededWithCallee, callee') <- analyzeExpr ReadOnly neededBefore callee
      let rebuiltApp = foldl applyOne callee' (zip (map fst applications) args')

      return (neededWithCallee, rebuiltApp)

isReadOnly :: Usage -> Bool
isReadOnly = \case
   ReadOnly -> True
   Handed _ -> False

analyzeEach
   :: Needed
   -> [(Usage, Expr Desugared)]
   -> Walk (Needed, [Expr LivenessAnalyzed])
analyzeEach neededAfter usagesAndExprs =
   foldM walkStep (neededAfter, []) (reverse usagesAndExprs)
      where
         walkStep
            :: (Needed, [Expr LivenessAnalyzed])
            -> (Usage, Expr Desugared)
            -> Walk (Needed, [Expr LivenessAnalyzed])
         walkStep (needed, done) (argUsage, arg) = do
            (needed', arg') <- analyzeExpr argUsage needed arg
            return (needed', arg' : done)

applicationUsages :: Expr Desugared -> [Expr Desugared] -> [Usage]
applicationUsages callee args = case callee of
   ExpCon {} -> map (const (Handed Stored)) args
   _         -> case exprMarks callee of
      Just marks -> map usageOfMark marks
      Nothing    -> map (const ReadOnly) args

applyOne
   :: Expr LivenessAnalyzed
   -> (Desugared, Expr LivenessAnalyzed)
   -> Expr LivenessAnalyzed
applyOne head' (info, operand) =
   ExpApp { info = livenessInfo Nothing info, head = head', operand = operand }

patternNames :: Pattern a -> [VarName]
patternNames = \case
   PatVar { name }       -> [name]
   PatTuple { elements } -> concatMap patternNames elements
   PatList { elements }  -> concatMap patternNames elements
   PatCon { args }       -> concatMap patternNames args
   _                     -> [] -- wildcard, literal

exprMarks :: Expr Desugared -> Maybe [Mark]
exprMarks expr = parameterMarks (exprAnnotation expr).ty

usageOfMark :: Mark -> Usage
usageOfMark = \case
   Read -> ReadOnly
   Take -> Handed PassedToTake

parameterMarks :: Type -> Maybe [Mark]
parameterMarks = \case
   TyFn params _ -> Just (map (.mark) params)
   _             -> Nothing

isLocal :: Maybe Resolution -> Bool
isLocal = \case
   Just (ResLocal _) -> True
   _ -> False

-- | A clone is made, is made only if the type's generics are copyable, or is an error.
cloneOutcome :: CopyRequirement -> NoMoveOutcome
cloneOutcome = \case
   NeverCopyable -> Reject
   CopyableIf required
      | S.null required -> Clone { inLoop = False }
      | otherwise       -> CloneIf { inLoop = False, requires = required }

decideUse
   :: SecondNameKind
   -> Desugared
   -> Path
   -> Needed
   -> Walk OwnershipDecision
decideUse kind info path neededAfter = do
   env      <- ask
   requirement <- lift $ copyRequirement info.ty
   let noMove cause = NoMove
         { valueType = info.ty
         , outcome = cloneOutcome requirement
         , ..
         }

   return $ case laterUse path neededAfter of
      _ | path.root `S.member` env.notOwned -> noMove NotOwned
      Just location                         -> noMove (OldNameLive location)
      Nothing                               -> Move

-- | A name, or a field of a name, with the root name and the getters down to it.
placeOf :: Expr Desugared -> Maybe (VarName, [Getter])
placeOf = \case
   ExpVar { info, name } | isLocal info.res -> Just (name, [])
   ExpVarGetter { base, getter }            -> fmap (\(name, getters) -> (name, getters ++ [getter])) (placeOf base)
   _                                        -> Nothing

-- | A use of a name or of a field path. The fields in @except@ are not part of the use.
analyzePath
   :: Usage
   -> S.Set FieldName
   -> Needed
   -> Expr Desugared
   -> Walk (Needed, Expr LivenessAnalyzed)
analyzePath usage except neededAfter expr = case placeOf expr of
   Nothing -> analyzeExpr usage neededAfter expr
   Just (name, getters) -> do
      let path = Path { root = name, fields = getters, except }
      let info = exprAnnotation expr
      let kind handed = if null getters then handed else FieldHandedOn
      decision <- case usage of
         Handed handed -> Just <$> decideUse (kind handed) info path neededAfter
         ReadOnly      -> pure Nothing

      -- a lambda bound to this name keeps its captures alive
      captures <- asks (M.findWithDefault S.empty name . (.lambdaCaptures))
      let keptAlive = M.fromList [(wholeName captured, info.location) | captured <- S.toList captures]

      return
         ( M.insert path info.location (M.union keptAlive neededAfter)
         , withDecision decision expr
         )

withDecision :: Maybe OwnershipDecision -> Expr Desugared -> Expr LivenessAnalyzed
withDecision decision = \case
   ExpVar { info, bind, name } ->
      ExpVar { info = livenessInfo decision info, bind, name }
   ExpVarGetter { info, base, getter } ->
      ExpVarGetter { info = livenessInfo decision info, base = fmap (livenessInfo Nothing) base, getter }
   other -> fmap (livenessInfo Nothing) other

-- | The base of a record update hands on its fields that the update does not replace.
analyzeRestOf
   :: S.Set FieldName
   -> Needed
   -> Expr Desugared
   -> Walk (Needed, Expr LivenessAnalyzed)
analyzeRestOf replaced neededAfter base = case placeOf base of
   Just _  -> analyzePath (Handed Stored) replaced neededAfter base
   Nothing -> do
      (needed, base') <- analyzeExpr (Handed Stored) neededAfter base
      let freshToMoved = if isFresh base then markMoved base' else base'

      return (needed, freshToMoved)

isFresh :: Expr a -> Bool
isFresh = \case
   ExpApp {}          -> True
   ExpCon {}          -> True
   ExpTuple {}        -> True
   ExpRecConstruct {} -> True
   ExpRecUpdate {}    -> True
   _                  -> False

markMoved :: Expr LivenessAnalyzed -> Expr LivenessAnalyzed
markMoved expr =
   let moved = expr.info { decision = Just Move }
   in withExprAnnotation moved expr
   
-- | For each name bound to a lambda: what the lambda captures, through other lambdas too.
lambdaBindings
   :: M.Map VarName (S.Set VarName)  -- ^ the lambdas bound outside
   -> [Let Desugared]
   -> M.Map VarName (S.Set VarName)
lambdaBindings = foldl addLambdaBinding

addLambdaBinding
   :: M.Map VarName (S.Set VarName)
   -> Let Desugared
   -> M.Map VarName (S.Set VarName)
addLambdaBinding known binding = case (binding.pat, binding.value) of
   (PatVar { name }, ExpLambda { lambda }) ->
      let captured = capturedNames lambda
          viaLambdas = map (\other -> M.findWithDefault S.empty other known) (S.toList captured)
      in M.insert name (S.unions (captured : viaLambdas)) known
   _ -> known

-- | The local names a lambda uses and does not bind.
capturedNames :: Lambda Desugared -> S.Set VarName
capturedNames lambda =
   let occurrences = concatMap (patternOccurrences . (.pat)) lambda.args ++ exprOccurrences lambda.body
       boundIds    = S.fromList [binderId | LocalBinder { binderId } <- occurrences]
   in S.fromList
      [ useName
      | LocalUse { useId, useName } <- occurrences
      , useId `S.notMember` boundIds
      ]

-- | A use or a binder of a local name, by id.
data Occurrence
   = LocalUse    { useId :: LocalId, useName :: VarName }
   | LocalBinder { binderId :: LocalId }

exprOccurrences :: Expr Desugared -> [Occurrence]
exprOccurrences = \case
   ExpVar { info, name } -> case info.res of
      Just (ResLocal localId) -> [LocalUse { useId = localId, useName = name }]
      _                       -> []
   ExpCon {}                         -> []
   ExpLit {}                         -> []
   ExpTuple { elements }             -> concatMap exprOccurrences elements
   ExpList { elements }              -> concatMap exprOccurrences elements
   ExpLambda { lambda }              -> concatMap (patternOccurrences . (.pat)) lambda.args ++ exprOccurrences lambda.body
   ExpApp { head = callee, operand } -> exprOccurrences callee ++ exprOccurrences operand
   ExpLetIn { letIn }                -> concatMap letOccurrences letIn.bindings ++ exprOccurrences letIn.bindExpr
   ExpMatch { match }                -> exprOccurrences match.baseExpr ++ concatMap wingOccurrences match.matches
   ExpIfThen { ifThenElse }          -> concatMap exprOccurrences [ifThenElse.ifExpr, ifThenElse.thenExpr, ifThenElse.elseExpr]
   ExpRecConstruct { construct }     -> concatMap (exprOccurrences . (.value)) construct.assigns
   ExpRecUpdate { update }           -> exprOccurrences update.base ++ concatMap (exprOccurrences . (.value)) update.assigns
   ExpVarGetter { base }             -> exprOccurrences base

letOccurrences :: Let Desugared -> [Occurrence]
letOccurrences binding = patternOccurrences binding.pat ++ exprOccurrences binding.value

wingOccurrences :: MatchWing Desugared -> [Occurrence]
wingOccurrences wing = patternOccurrences wing.pat ++ exprOccurrences wing.body

patternOccurrences :: Pattern Desugared -> [Occurrence]
patternOccurrences = \case
   PatVar { info } -> case info.res of
      Just (ResLocal localId) -> [LocalBinder { binderId = localId }]
      _                       -> []
   PatTuple { elements } -> concatMap patternOccurrences elements
   PatList { elements }  -> concatMap patternOccurrences elements
   PatCon { args }       -> concatMap patternOccurrences args
   _                     -> []
