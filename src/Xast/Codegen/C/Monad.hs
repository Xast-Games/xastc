module Xast.Codegen.C.Monad where

import Control.Monad.Identity (Identity)
import Control.Monad.Reader (ReaderT (runReaderT))

import Xast.Codegen.C.Types (EcsTag)
import Xast.Lowerer.Types (KirName, KirTypeDef, KirIntrinsicDef)

data CCodegenEnv = CCodegenEnv
   { types      :: [KirTypeDef]
   , ecsTags    :: [EcsTag]           -- ^ ECS types without data
   , singletons :: [KirName]          -- ^ ECS types with the singleton trait
   , intrinsics :: [KirIntrinsicDef]  -- ^ intrinsic instances the program uses
   }
   deriving Show

type CCodegen =
   ReaderT CCodegenEnv
   Identity

runCodegen
   :: CCodegen a
   -> CCodegenEnv
   -> Identity a
runCodegen = runReaderT