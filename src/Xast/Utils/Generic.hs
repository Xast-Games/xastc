module Xast.Utils.Generic where

import Control.Exception (Exception, throw)

import Text.Megaparsec (SourcePos)

-- | Inverse functor: applied monadic function to regular value 
-- (instead of regular function to monadic value)
(<--) :: Functor m => m (a -> b) -> a -> m b
f <-- a = fmap (\fm -> fm a) f

infixl 3 <--

(|>) :: a -> (a -> b) -> b
x |> f = f x

infixl 1 |>

unreachableWith :: String -> a
unreachableWith msg = error ("Entered unreachable state with: " ++ msg)

-- | A feature the compiler does not support yet. The driver reports it as a compile error.
data NotImplemented = NotImplemented
   { feature  :: String
   , position :: Maybe SourcePos  -- ^ where in the program the feature was asked for
   }
   deriving Show

instance Exception NotImplemented

todo__ :: String -> a
todo__ feature = throw NotImplemented { feature = feature, position = Nothing }

-- | Like 'todo__', for a feature asked for at a known place of the program.
todoAt__
   :: SourcePos  -- ^ where the program asks for the feature
   -> String     -- ^ the feature, e.g. @tuple patterns@
   -> a
todoAt__ place feature = throw NotImplemented { feature = feature, position = Just place }

skip :: Applicative m => m ()
skip = pure ()