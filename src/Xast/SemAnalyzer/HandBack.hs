{-# LANGUAGE LambdaCase #-}
module Xast.SemAnalyzer.HandBack
   ( checkHandBack
   , declaredPairings
   , pairedSlots
   ) where

import qualified Data.Map as M

import Control.Monad (guard, when)

import Data.Foldable (for_)
import Data.List (foldl')
import Data.Maybe (isJust)

import Xast.AST
import Xast.Error.Types
import Xast.SemAnalyzer.Liveness (scrutineeParts)
import Xast.SemAnalyzer.Monad (SemAnalyzer, errSem)
import Xast.SemAnalyzer.Types (FuncSig (..), ModuleInfo (..), SymTable (..), SymbolInfo (..))

-- | What the check knows at a point of the body.
data HandBackEnv = HandBackEnv
   { spans    :: M.Map ConstructorId Int      -- ^ the number of constructors of the type of each constructor
   , pairings :: M.Map CalleeId [(Int, Int)]  -- ^ the (result, parameter) pairs of each function, from its declaration
   , owners   :: M.Map LocalId Int            -- ^ a variable that is a parameter, by the index of that parameter
   , shapes   :: M.Map Int Shape              -- ^ a parameter that was taken apart, and into what
   , bundles  :: M.Map LocalId [Maybe Int]    -- ^ a name for all results of a call: the parameter each result hands back
   , copies   :: M.Map LocalId Int
   }

-- | A function that a call names.
type CalleeId = Either FunctionId ExternId

-- | What a parameter was taken apart into: its parts can build a new value of the same size.
data Shape
   = TupleShape Int
   | ConstructorShape CtorName Int

-- | One @*@ result of a function and the parameter it hands back.
data Slot = Slot
   { index     :: Int  -- ^ the position among the results
   , count     :: Int  -- ^ the number of results
   , parameter :: Int  -- ^ the position of the paired parameter
   }

data Problem = Problem
   { location :: Location
   , problem  :: HandBackProblem
   }

-- | The value in every @*@ result slot of a function is its paired @*@ parameter.
checkHandBack
   :: M.Map ConstructorId Int
   -> M.Map CalleeId [(Int, Int)]
   -> Program LivenessAnalyzed
   -> SemAnalyzer ()
checkHandBack spans pairings program =
   for_ [ impl | StmtFunc (FnImpl impl) <- program.stmts ] $ \impl ->
      for_ (M.lookup impl.name (definitionsOf program)) (checkFunction spans pairings impl)

-- | The pairs of every function, taken from its declaration, where a generic @*b@ is still @*b@.
--   A call has the types filled in, and two parameters of the same type could not be told apart.
declaredPairings :: SymTable -> M.Map CalleeId [(Int, Int)]
declaredPairings symTable = M.fromList
   [ (callee, pairedSlots signature.params signature.results)
   | moduleInfo <- M.elems symTable.modules
   , symbol <- M.elems moduleInfo.symbols
   , (callee, signature) <- declared symbol
   ]

declared :: SymbolInfo -> [(CalleeId, FuncSig)]
declared = \case
   SymbolFn { functionId, funcSig }     -> [(Left functionId, funcSig)]
   SymbolExternFn { externId, funcSig } -> [(Right externId, funcSig)]
   _                                    -> []

definitionsOf :: Program a -> M.Map FunctionName FuncDef
definitionsOf program =
   M.fromList [ (definition.name, definition) | StmtFunc (FnDef definition) <- program.stmts ]

checkFunction :: M.Map ConstructorId Int -> M.Map CalleeId [(Int, Int)] -> FuncImpl LivenessAnalyzed -> FuncDef -> SemAnalyzer ()
checkFunction spans pairings impl definition = do
   let parameters = map (.node) definition.args
   let results    = map (.node) definition.results
   let variables  = parameterVariables impl.body
   let env        = HandBackEnv
         { spans  = spans
         , pairings = pairings
         , owners = M.fromList [ (localId, position) | (position, Just localId) <- zip [0 ..] (map localIdOf variables) ]
         , shapes = M.empty
         , copies = M.empty
         , bundles = M.empty
         }
   let slots =
         [ Slot { index, count = length results, parameter }
         | (index, parameter) <- pairedSlots parameters results
         ]

   when (length variables == length parameters) $
      for_ slots $ \slot ->
         reportProblems (Just impl.name) (results !! slot.index).ty (checkSlot env slot impl.body)

   for_ (lambdasIn impl.body) (checkLambda env)

reportProblems :: Maybe FunctionName -> Type -> [Problem] -> SemAnalyzer ()
reportProblems function resultType problems =
   for_ problems $ \found ->
      errSem SEHandBackBroken
         { location   = found.location
         , function   = function
         , resultType = resultType
         , problem    = found.problem
         }

-- | A lambda whose type has a @*@ result hands back the parameter that its result is paired with.
checkLambda :: HandBackEnv -> (LivenessAnalyzed, Lambda LivenessAnalyzed) -> SemAnalyzer ()
checkLambda outer (info, lambda) = case info.ty of
   TyFn parameters results | any ((== Take) . (.mark)) results -> do
      let ownEnv = outer { owners = M.empty, shapes = M.empty, bundles = M.empty, copies = M.empty }
      let env = foldl' bindLambdaParameter ownEnv (zip [0 ..] lambda.args)
      for_ (pairedSlots parameters results) $ \(index, parameter) ->
         reportProblems Nothing (results !! index).ty
            (checkSlot env Slot { index, count = length results, parameter } lambda.body)
   _ -> pure ()

-- | A lambda parameter stands for itself: its name is the parameter at that position.
bindLambdaParameter :: HandBackEnv -> (Int, LambdaParam LivenessAnalyzed) -> HandBackEnv
bindLambdaParameter env (position, parameter) = bindPattern env (Just position) parameter.pat

-- | Every lambda in the expression, the inner ones too.
lambdasIn :: Expr a -> [(a, Lambda a)]
lambdasIn expr = ownLambda expr ++ concatMap lambdasIn (subexpressions expr)

ownLambda :: Expr a -> [(a, Lambda a)]
ownLambda = \case
   ExpLambda { info, lambda } -> [(info, lambda)]
   _                          -> []

-- | The variables of the tuple that the desugared body matches on.
parameterVariables :: Expr LivenessAnalyzed -> [Expr LivenessAnalyzed]
parameterVariables = \case
   ExpMatch { match } -> scrutineeParts match.baseExpr
   _                  -> []

localIdOf :: Expr LivenessAnalyzed -> Maybe LocalId
localIdOf = \case
   ExpVar { info } -> localIdIn info
   _               -> Nothing

localIdIn :: LivenessAnalyzed -> Maybe LocalId
localIdIn info = case info.res of
   Just (ResLocal localId) -> Just localId
   _                       -> Nothing

-- | Each @*@ result with the first unused @*@ parameter of its type, as (result, parameter) positions.
pairedSlots :: [MarkedType] -> [MarkedType] -> [(Int, Int)]
pairedSlots parameters results = pairResults
   [ (position, parameter.ty) | (position, parameter) <- zip [0 ..] parameters, parameter.mark == Take ]
   [ (position, result.ty)    | (position, result)    <- zip [0 ..] results,    result.mark == Take ]

pairResults :: [(Int, Type)] -> [(Int, Type)] -> [(Int, Int)]
pairResults _ [] = []
pairResults free ((resultPosition, resultType) : rest) =
   case break ((== resultType) . snd) free of
      (before, (parameterPosition, _) : after) ->
         (resultPosition, parameterPosition) : pairResults (before ++ after) rest
      (_, []) -> pairResults free rest

-- | The problems of one result slot, down every branch of the body.
checkSlot :: HandBackEnv -> Slot -> Expr LivenessAnalyzed -> [Problem]
checkSlot env slot = \case
   ExpLetIn { letIn } ->
      checkSlot (foldl' bindLet env letIn.bindings) slot letIn.bindExpr

   ExpIfThen { ifThenElse } ->
      concatMap (checkSlot env slot) [ifThenElse.thenExpr, ifThenElse.elseExpr]

   ExpMatch { match } ->
      concat [ checkSlot (bindWing env match.baseExpr wing.pat) slot wing.body | wing <- match.matches ]

   expr | slot.count == 1 -> checkValue env slot.parameter expr
        | otherwise       -> checkOfSeveral env slot expr

-- | The slot of a function with several results: a tuple of them, or a call that returns them.
checkOfSeveral 
   :: HandBackEnv 
   -> Slot 
   -> Expr LivenessAnalyzed 
   -> [Problem]
checkOfSeveral env slot = \case
   ExpTuple { elements } | length elements == slot.count ->
      checkValue env slot.parameter (elements !! slot.index)

   ExpVar { info }
      | Just localId <- localIdIn info
      , Just bundle  <- M.lookup localId env.bundles
      , bundle `at` slot.index == Just (Just slot.parameter) -> []

   expr | callHandsBack env slot.count expr slot.index == Just slot.parameter -> []
        | otherwise -> [Problem (locationOf expr) HandsBackFreshValue]

-- | The value in the slot is the parameter, a record update of it, a call that hands it back,
--   or a new value of the shape the parameter was taken apart into.
checkValue :: HandBackEnv -> Int -> Expr LivenessAnalyzed -> [Problem]
checkValue env parameter expr
   | identityOf env expr == Just parameter = []
   | refills env parameter expr            = []
   | otherwise                             = [Problem (locationOf expr) (diagnose env parameter expr)]

diagnose :: HandBackEnv -> Int -> Expr LivenessAnalyzed -> HandBackProblem
diagnose env parameter = \case
   ExpRecUpdate { update } ->
      diagnose env parameter update.base

   ExpVar { info }
      | Just localId <- localIdIn info
      , Just owner   <- M.lookup localId env.owners
      , owner == parameter -> HandsBackCopy

      | Just localId <- localIdIn info
      , Just _ <- M.lookup localId env.copies -> HandsBackCopy

   expr
      | isJust (identityOf env expr) -> HandsBackOtherParameter
      | otherwise                    -> HandsBackFreshValue

locationOf :: Expr LivenessAnalyzed -> Location
locationOf expr = (exprAnnotation expr).location

-- | The parameter that the value is, without a copy: a variable that stands for it,
--   a record update of it, or the result of a call that hands it back.
identityOf :: HandBackEnv -> Expr LivenessAnalyzed -> Maybe Int
identityOf env = \case
   ExpVar { info } -> do
      guard (notCopied info)
      localId <- localIdIn info
      M.lookup localId env.owners
   ExpRecUpdate { update } -> identityOf env update.base
   expr@ExpApp {}          -> callHandsBack env 1 expr 0
   _                       -> Nothing

copyOf :: HandBackEnv -> Expr LivenessAnalyzed -> Maybe Int
copyOf env = \case
   ExpVar { info } -> do
      guard (not (notCopied info))
      localId <- localIdIn info
      M.lookup localId env.owners
   _ -> Nothing

bindCopy :: HandBackEnv -> Maybe Int -> Pattern LivenessAnalyzed -> HandBackEnv
bindCopy env copied pattern' = case (copied, pattern') of
   (Just parameter, PatVar { info })
      | Just localId <- localIdIn info -> env { copies = M.insert localId parameter env.copies }
   _ -> env

-- | A use that is not a clone of the variable.
notCopied :: LivenessAnalyzed -> Bool
notCopied info = case info.decision of
   Just NoMove {} -> False
   _              -> True

-- | The call returns @count@ results, and its result @position@ is a @*@ result
--   paired with a parameter whose argument is a parameter of the function: which one.
callHandsBack :: HandBackEnv -> Int -> Expr LivenessAnalyzed -> Int -> Maybe Int
callHandsBack env count expr position = do
   let (callee, arguments) = applicationSpine expr
   TyFn parameters results <- Just (exprAnnotation callee).ty
   guard (length arguments == length parameters && length results == count)
   let pairs = case calleeIdOf callee >>= (`M.lookup` env.pairings) of
         Just declaredPairs -> declaredPairs
         Nothing            -> pairedSlots parameters results
   argument <- lookup position pairs >>= (arguments `at`)
   identityOf env argument

-- | The declared function that a call names, if it names one.
calleeIdOf :: Expr LivenessAnalyzed -> Maybe CalleeId
calleeIdOf = \case
   ExpVar { info } -> case info.res of
      Just (ResFunction functionId)     -> Just (Left functionId)
      Just (ResExternFunction externId) -> Just (Right externId)
      _                                 -> Nothing
   _ -> Nothing

at :: [a] -> Int -> Maybe a
at items position
   | position >= 0 && position < length items = Just (items !! position)
   | otherwise                                = Nothing

-- | A new value made of the parts of the parameter, at the same size.
refills :: HandBackEnv -> Int -> Expr LivenessAnalyzed -> Bool
refills env parameter expr = case M.lookup parameter env.shapes of
   Nothing    -> False
   Just shape -> builds shape expr

builds :: Shape -> Expr LivenessAnalyzed -> Bool
builds shape expr = case (shape, expr) of
   (TupleShape size, ExpTuple { elements })
      -> length elements == size
   (ConstructorShape ctor size, ExpCon { ctor = built })
      -> built == ctor && size == 0
   (ConstructorShape ctor size, ExpApp {})
      | (ExpCon { ctor = built }, arguments) <- applicationSpine expr
      -> built == ctor && length arguments == size
   (ConstructorShape ctor size, ExpRecConstruct { construct })
      -> construct.con == ctor && length construct.assigns == size
   _ -> False

-- #### What stands for a parameter ####

bindLet :: HandBackEnv -> Let LivenessAnalyzed -> HandBackEnv
bindLet env binding = case binding.pat of
   PatTuple { elements }
      | Just results <- resultCountOf binding.value
      , results == length elements ->
         foldl' (bindResult binding.value results) env (zip [0 ..] elements)

   PatVar { info }
      | Just results <- resultCountOf binding.value
      , results > 1
      , Just localId <- localIdIn info ->
         env { bundles = 
            M.insert 
               localId
               [ callHandsBack env results binding.value position | position <- [0 .. results - 1] ]
               env.bundles
            }
   pattern' ->
      let bound = bindPattern env (identityOf env binding.value) pattern'
      in bindCopy bound (copyOf env binding.value) pattern'

-- | A name for one of the results of a call stands for the parameter that the call hands back there.
bindResult :: Expr LivenessAnalyzed -> Int -> HandBackEnv -> (Int, Pattern LivenessAnalyzed) -> HandBackEnv
bindResult call count env (position, element) =
   bindPattern env (callHandsBack env count call position) element

-- | The number of results of a call.
resultCountOf :: Expr LivenessAnalyzed -> Maybe Int
resultCountOf = \case
   expr@ExpApp {}
      | TyFn _ results <- (exprAnnotation (fst (applicationSpine expr))).ty -> Just (length results)
   _ -> Nothing

-- | A match arm: the parts of a matched tuple go to the parts of its pattern.
bindWing :: HandBackEnv -> Expr LivenessAnalyzed -> Pattern LivenessAnalyzed -> HandBackEnv
bindWing env scrutinee pattern' = case (scrutinee, pattern') of
   (ExpTuple { elements = parts }, PatTuple { elements = patterns })
      | length parts == length patterns ->
         foldl' bindPart env (zip parts patterns)
   _ -> bindLet env (Let { pat = pattern', value = scrutinee })

-- | A part of a matched tuple goes to the part of the pattern at the same place.
bindPart :: HandBackEnv -> (Expr LivenessAnalyzed, Pattern LivenessAnalyzed) -> HandBackEnv
bindPart env (part, pattern') = bindPattern env (identityOf env part) pattern'

-- | A name bound to a parameter stands for it, and a pattern that takes it apart
--   remembers into what.
bindPattern :: HandBackEnv -> Maybe Int -> Pattern LivenessAnalyzed -> HandBackEnv
bindPattern env owner pattern' = case (owner, pattern') of
   (Nothing, _) -> env
   (Just parameter, PatVar { info })
      | Just localId <- localIdIn info -> env { owners = M.insert localId parameter env.owners }
   (Just parameter, PatTuple { elements }) ->
      env { shapes = M.insert parameter (TupleShape (length elements)) env.shapes }
   (Just parameter, PatCon { info, ctor, args })
      | Just (ResConstructor constructorId) <- info.res
      , M.lookup constructorId env.spans == Just 1 ->
         env { shapes = M.insert parameter (ConstructorShape ctor (length args)) env.shapes }
   _ -> env
