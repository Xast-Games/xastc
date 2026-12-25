module Xast.Utils.Generic where

import Control.Exception (Exception, throw)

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
newtype NotImplemented = NotImplemented String
   deriving Show

instance Exception NotImplemented

todo__ :: String -> a
todo__ feature = throw (NotImplemented feature)
