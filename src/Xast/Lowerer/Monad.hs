module Xast.Lowerer.Monad where

import Control.Monad.Identity (Identity)
import Control.Monad.State (StateT (runStateT), get, put)
import Control.Monad.Writer (WriterT (runWriterT))

import Data.Text (pack)

import Xast.Lowerer.Types

type Lowerer =
   WriterT [KirTypeDef]
      ( StateT
         LowerState
         Identity
      )

runLowerer 
   :: LowerState 
   -> Lowerer a 
   -> Identity ((a, [KirTypeDef]), LowerState)
runLowerer state lowerer =
   runStateT (runWriterT lowerer) state

freshKirName :: Lowerer KirName
freshKirName = do
   state <- get
   let supply = state.nameSupply
   put state { nameSupply = supply + 1 }
   return $ KirName (pack ("t" <> show supply))

freshKirLocalId :: Lowerer KirLocalId
freshKirLocalId = do
   state <- get
   let supply = state.nameSupply
   put state { nameSupply = supply + 1 }
   return $ KirLocalId supply