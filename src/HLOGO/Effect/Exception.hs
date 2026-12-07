{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeOperators #-}

module HLOGO.Effect.Exception
  ( ExceptionF (..)
  , throw
  , reinterpretException
  , exceptionHandler
  , runException
  ) where

import Control.Monad.Free (Free (..), liftF)
import HLOGO.Syntax

data ExceptionF e k = Throw e k
  deriving (Functor)

throw :: (ExceptionF e :<: f) => e -> HLOGO f ()
throw e = liftF (inj (Throw e ()))

-- | Deep 'ExceptionF' handlers
--
-- @
-- reinterpretException pure (\_e _k -> pure ())   -- abandon the rest
-- reinterpretException pure (\_e k  -> k)         -- ignore and continue
-- reinterpretException pure (\e _k -> recovery e) -- replace the rest
-- @
--
-- The clauses work in @g :+: f@: they may introduce their own effects
-- in @g@ on top of the program's remaining stack @f@.
reinterpretException :: (Functor f, Functor g)
                     => (a -> HLOGO (g :+: f) r)                      -- ^ meaning of a result
                     -> (e -> HLOGO (g :+: f) r -> HLOGO (g :+: f) r) -- ^ meaning of a throw
                     -> HLOGO (ExceptionF e :+: f) a -> HLOGO (g :+: f) r
reinterpretException pure_ throw_ = go
  where
    go (Pure a) = pure_ a
    go (Free (Inl (Throw e k))) = throw_ e (go k)
    go (Free (Inr t)) = Free (Inr (fmap go t))

-- | The no-layer 'reinterpretException' derived by pinning @g@ to 'VoidF'.
exceptionHandler :: (Functor f)
                 => (a -> HLOGO f r)              -- ^ meaning of a result
                 -> (e -> HLOGO f r -> HLOGO f r) -- ^ meaning of a throw
                 -> HLOGO (ExceptionF e :+: f) a -> HLOGO f r
exceptionHandler pure_ throw_ = 
  narrow . reinterpretException (widen . pure_) (\e k -> widen (throw_ e (narrow k)))

-- | Interpret exceptions as 'Either'.
runException :: (Functor f) => HLOGO (ExceptionF e :+: f) a -> HLOGO f (Either e a)
runException = exceptionHandler (pure . Right) (\e _ -> pure (Left e))
