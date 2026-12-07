{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeOperators #-}

-- | Randomness: one world rolling dice — the opposite semantics of
-- 'HLOGO.Effect.Nondet.choose', whose handlers explore every candidate.

module HLOGO.Effect.Random
  ( RandomF (..)
  , randomR
  , randomPick
  , reinterpretRandom
  , randomHandler
  , handleRandom
  , handleRandomFork
  , splitGens
  ) where

import Control.Monad.Free (Free (..), liftF)
import Data.List (unfoldr)
import HLOGO.Compile (ForkF (..), fork)
import HLOGO.Syntax
import System.Random (Random, RandomGen, split)
import qualified System.Random as SR (randomR)

data RandomF k where
  RandomR :: (Random a) => (a, a) -> (a -> k) -> RandomF k

instance Functor RandomF where
  fmap f (RandomR range k) = RandomR range (f . k)

-- | Draw a pseudorandom value in @[lo, hi]@.
randomR :: (RandomF :<: f, Random a) => (a, a) -> HLOGO f a
randomR range = liftF (inj (RandomR range id))

-- | Pick an element uniformly at random.
randomPick :: (RandomF :<: f) => [a] -> HLOGO f a
randomPick [] = error "randomPick: empty list"
randomPick xs = (xs !!) <$> randomR (0, length xs - 1)

-- | Deep 'RandomF' handlers
--
-- @
-- reinterpretRandom pure (\(lo, _) k -> k lo)  -- deterministic: always the lower bound
-- @
--
-- The clauses work in @g :+: f@: they may introduce their own effects
-- in @g@ on top of the program's remaining stack @f@.
reinterpretRandom :: (Functor f, Functor g)
                  => (a -> HLOGO (g :+: f) r)                                                          -- ^ meaning of a result
                  -> (forall x. (Random x) => (x, x) -> (x -> HLOGO (g :+: f) r) -> HLOGO (g :+: f) r) -- ^ meaning of a draw
                  -> HLOGO (RandomF :+: f) a -> HLOGO (g :+: f) r
reinterpretRandom pure_ draw_ = go
  where
    go (Pure a) = pure_ a
    go (Free (Inl (RandomR range k))) = draw_ range (go . k)
    go (Free (Inr t)) = Free (Inr (fmap go t))

-- | The no-layer 'reinterpretRandom' derived by pinning @g@ to 'VoidF'.
randomHandler :: (Functor f)
              => (a -> HLOGO f r)
              -> (forall x. (Random x) => (x, x) -> (x -> HLOGO f r) -> HLOGO f r)
              -> HLOGO (RandomF :+: f) a -> HLOGO f r
randomHandler pure_ draw_ =
  narrow . reinterpretRandom (widen . pure_) (\range k -> widen (draw_ range (narrow . k)))

-- | The shared-stream semantics of randomness: at a fork every child
-- world inherits the same generator state, so sibling worlds roll the
-- same sequence. The two semantics of RandomF + NondetF are selected by
-- stack order:
--
-- * shared stream: @'HLOGO.Effect.Nondet.handleNondetFork' . handleRandom g@
-- * independent stream (split at forks): @'HLOGO.Effect.Nondet.handleNondetRandomFork' g@
--
-- The shared stream is threaded strictly through the fold; no intermediate
-- 'StateF' program is constructed.
handleRandom :: forall g f a. (RandomGen g, Functor f) => g -> HLOGO (RandomF :+: f) a -> HLOGO f a
handleRandom = go
  where
    go :: g -> HLOGO (RandomF :+: f) b -> HLOGO f b
    go _ (Pure a) = Pure a
    go gen (Free (Inl (RandomR range k))) =
      let (x, gen') = SR.randomR range gen
       in gen' `seq` go gen' (k x)
    go gen (Free (Inr layer)) = Free (fmap (go gen) layer)

-- | The independent-stream semantics of randomness: a world fork is a
-- generator split over the 'splitGens' chain, so a world's random
-- sequence depends only on its fork path — never on sibling rolls,
-- candidate counts, or scheduling.
handleRandomFork :: (RandomGen g, Functor f) => g -> HLOGO (ForkF :+: RandomF :+: f) a -> HLOGO (ForkF :+: f) a
handleRandomFork _ (Pure a) = Pure a
handleRandomFork g (Free (Inl (Fork ks))) =
  fork (zipWith handleRandomFork (splitGens g) ks)
handleRandomFork g (Free (Inl (Collect sub k))) =
  Free (Inl (Collect sub (handleRandomFork g . k)))
handleRandomFork g (Free (Inr (Inl (RandomR range k)))) =
  let (x, g') = SR.randomR range g in handleRandomFork g' (k x)
handleRandomFork g (Free (Inr (Inr other))) =
  Free (Inr (fmap (handleRandomFork g) other))

-- | Infinite chain of generators, one for each child index.
splitGens :: (RandomGen g) => g -> [g]
splitGens = unfoldr (Just . split)
