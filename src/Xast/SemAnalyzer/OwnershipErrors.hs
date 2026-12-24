{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RecordWildCards #-}
module Xast.SemAnalyzer.OwnershipErrors
   ( reportRejectedUses
   ) where

import Data.Foldable (for_)

import Xast.AST
import Xast.Error.Types
import Xast.SemAnalyzer.Monad (SemAnalyzer, errSem)

-- | Every use that needs a copy of a value that cannot be copied is an error.
reportRejectedUses :: Program LivenessAnalyzed -> SemAnalyzer ()
reportRejectedUses program =
   for_ program.stmts $ \case
      StmtFunc (FnImpl impl) -> mapM_ reportRejectedUse impl.body
      _                      -> pure ()

reportRejectedUse :: LivenessAnalyzed -> SemAnalyzer ()
reportRejectedUse info = case info.decision of
   Just NoMove { kind, cause, valueType, outcome = Reject } ->
      errSem SESecondNameNotCopyable
         { location = info.location
         , ..
         }
   _ -> pure ()
