{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeOperators #-}

module HLOGO.Effect.State
  ( StateF (..)
  , getState
  , putState
  , modifyState
  , getVar
  , setVar
  , modifyVar
  , reinterpretState
  , stateHandler
  , handleState
  , runState
  ) where

import Control.Monad.Free (Free (..), liftF)
import Data.Map (Map)
import qualified Data.Map as Map
import HLOGO.Syntax

data StateF s k = Get (s -> k) | Put s k
  deriving (Functor)

getState :: (StateF s :<: f) => HLOGO f s
getState = liftF (inj (Get id))

putState :: (StateF s :<: f) => s -> HLOGO f ()
putState s = liftF (inj (Put s ()))

modifyState :: (StateF s :<: f) => (s -> s) -> HLOGO f ()
modifyState f = getState >>= putState . f

-- | Read a named variable; 0 when unassigned (LOGO tradition).
getVar :: (StateF (Map String Double) :<: f) => String -> HLOGO f Double
getVar name = Map.findWithDefault 0 name <$> getState

setVar :: (StateF (Map String Double) :<: f) => String -> Double -> HLOGO f ()
setVar name val = getState >>= putState . Map.insert name val

modifyVar :: (StateF (Map String Double) :<: f) => String -> (Double -> Double) -> HLOGO f ()
modifyVar name f = do
  v <- getVar name
  setVar name (f v)

-- | Deep 'StateF' handlers
--
-- The clauses work in @g :+: f@: they may introduce their own effects
-- in @g@ on top of the program's remaining stack @f@.
reinterpretState :: (Functor f, Functor g)
                 => (c -> a -> HLOGO (g :+: f) r)                             -- ^ meaning of a result
                 -> (c -> (s -> c -> HLOGO (g :+: f) r) -> HLOGO (g :+: f) r) -- ^ meaning of a read
                 -> (c -> s -> (c -> HLOGO (g :+: f) r) -> HLOGO (g :+: f) r) -- ^ meaning of a write
                 -> c                                                         -- ^ initial context
                 -> HLOGO (StateF s :+: f) a
                 -> HLOGO (g :+: f) r
reinterpretState pure_ get_ put_ = go
  where
    go c (Pure a) = pure_ c a
    go c (Free (Inl (Get k))) =
      get_ c (\s c' -> go c' (k s))
    go c (Free (Inl (Put s k))) =
      put_ c s (\c' -> go c' k)
    go c (Free (Inr layer)) = Free (Inr (fmap (go c) layer))

-- | The no-layer 'reinterpretState' derived by pinning @g@ to 'VoidF'.
-- The ordinary state semantics is one instance:
--
-- @
-- stateHandler (\_ -> pure) (\s k -> k s s) (\_ s' k -> k s') s0
-- @
stateHandler :: (Functor f)
             => (c -> a -> HLOGO f r)
             -> (c -> (s -> c -> HLOGO f r) -> HLOGO f r)
             -> (c -> s -> (c -> HLOGO f r) -> HLOGO f r)
             -> c
             -> HLOGO (StateF s :+: f) a
             -> HLOGO f r
stateHandler pure_ get_ put_ c0 =
  narrow . reinterpretState
    (\c a -> widen (pure_ c a))
    (\c k -> widen (get_ c (\s c' -> narrow (k s c'))))
    (\c s k -> widen (put_ c s (\c' -> narrow (k c'))))
    c0

-- | Thread state through the program and discard the final value.
handleState :: (Functor f) => s -> HLOGO (StateF s :+: f) a -> HLOGO f a
handleState = stateHandler (\s a -> pure a) (\s k -> k s s) (\_ s' k -> k s')

-- | 'handleState' with the final state surfaced: @(value, final state)@.
runState :: (Functor f) => s -> HLOGO (StateF s :+: f) a -> HLOGO f (a, s)
runState = stateHandler (\s a -> pure (a, s)) (\s k -> k s s) (\_ s' k -> k s')
