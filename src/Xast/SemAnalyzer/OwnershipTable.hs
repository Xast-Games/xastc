{-# LANGUAGE LambdaCase #-}
module Xast.SemAnalyzer.OwnershipTable where

import qualified Data.Map as M
import qualified Data.Set as S

import Control.Monad.Reader (ReaderT)

import Data.List (isPrefixOf)

import Xast.AST
import Xast.SemAnalyzer.Monad (SemAnalyzer)

-- #### OWNERSHIP ANALYSIS TABLE ####

type Walk = ReaderT WalkEnv SemAnalyzer

-- | A place that a later instruction uses: a name, or a part of it.
data Path = Path
   { root   :: VarName
   , fields :: [Getter]         -- ^ from the name down to the part
   , except :: S.Set FieldName  -- ^ the fields of the part that it leaves out
   }
   deriving (Eq, Ord, Show)

-- | The places that are used later, with the nearest use of each.
type Needed = M.Map Path Location

wholeName :: VarName -> Path
wholeName name = Path { root = name, fields = [], except = S.empty }

-- | Whether the two places share storage: one contains the other.
overlaps :: Path -> Path -> Bool
overlaps first second
   | first.root /= second.root                     = False
   | length first.fields <= length second.fields   = contains first second
   | otherwise                                     = contains second first

-- | Whether the outer place holds the inner one, and does not leave it out.
contains :: Path -> Path -> Bool
contains outer inner =
   outer.fields `isPrefixOf` inner.fields
      && not (leavesOut outer.except (drop (length outer.fields) inner.fields))

-- | Whether the path goes into one of the fields that are left out.
leavesOut :: S.Set FieldName -> [Getter] -> Bool
leavesOut except = \case
   GetField field : _ -> field `S.member` except
   _                  -> False

-- | The nearest later use of a place that overlaps this one.
laterUse :: Path -> Needed -> Maybe Location
laterUse path needed = case [location | (other, location) <- M.toList needed, overlaps path other] of
   []        -> Nothing
   locations -> Just (minimum locations)

-- | The places that remain once the given names go out of scope.
withoutRoots :: S.Set VarName -> Needed -> Needed
withoutRoots names = M.filterWithKey (\path _ -> path.root `S.notMember` names)

data Usage
   = ReadOnly              -- T, match wing, condition
   | Handed SecondNameKind -- *T, let value, returned, stored, captured

data WalkEnv = WalkEnv
   { notOwned        :: S.Set VarName
   , lambdaCaptures  :: M.Map VarName (S.Set VarName)  -- ^ lambda names and their captures
   }

newtype OwnershipTable = OwnershipTable 
   { summaries :: M.Map FunctionId Summary
   }
   deriving (Eq, Show)

emptyOwnershipTable :: OwnershipTable
emptyOwnershipTable = OwnershipTable M.empty

-- | How a function treats its arguments, so that callers and monomorphization need not read the body.
newtype Summary = Summary
   { parameters :: [ParameterSummary]
   }
   deriving (Eq, Show)

data ParameterSummary = ParameterSummary
   { mark       :: Mark
   , returned   :: Bool              -- ^ can flow into the result
   , stored     :: Bool              -- ^ can flow into storage or a captured value
   , duplicated :: Maybe Location    -- ^ the place that uses it twice, so the type must be copyable
   }
   deriving (Eq, Show)
