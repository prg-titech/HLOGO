{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TypeOperators #-}

-- | Nondeterminism: 'choose' offers candidates; the handler decides what
-- a choice means.

module HLOGO.Effect.Nondet
  ( NondetF (..)
  , choose
  , branch
  , guard
  , reinterpretNondet
  , nondetHandler
  , handleNondet
  , parkBranches
  , handleNondetPark
  , handleNondetFork
  , handleNondetCappedFork
  , handleNondetRandomFork
  , translateNondetFork
  , handlePickRandom
  , handlePickFirst
  , pickWith
  ) where

import Control.Monad (join)
import Control.Monad.Free (Free (..), liftF)
import HLOGO.Compile (ForkF (..), collect, fork)
import HLOGO.Syntax
import HLOGO.DSL (TurtleF, getTurtle, relocateTo)
import HLOGO.Effect.Random (RandomF, handleRandomFork, randomPick)
import System.Random (RandomGen)

data NondetF k where
  Choose :: [a] -> (a -> k) -> NondetF k

instance Functor NondetF where
  fmap f (Choose xs k) = Choose xs (f . k)

choose :: (NondetF :<: f) => [a] -> HLOGO f a
choose xs = liftF (inj (Choose xs id))

-- | 'choose' at the program type: pick one of these PROGRAMS.
branch :: (NondetF :<: f) => [HLOGO f a] -> HLOGO f a
branch ps = join (choose ps)

-- | Predicate filter: when the condition fails, the current world is a dead
-- end.
guard :: (NondetF :<: f) => Bool -> HLOGO f ()
guard p = choose (if p then [()] else [])

-- | Deep 'NondetF' handlers
--
-- @
-- reinterpretNondet (pure . (:[])) (\xs k -> concat <$> mapM k xs) -- explore all
-- reinterpretNondet pure           (\xs k -> h xs >>= k)           -- pick one
-- reinterpretNondet pure           (\xs k -> fork (map k xs))      -- fork worlds
-- @
--
-- The clauses work in @g :+: f@: they may introduce their own effects
-- in @g@ on top of the program's remaining stack @f@.
reinterpretNondet :: (Functor f, Functor g)
                  => (a -> HLOGO (g :+: f) r)                                         -- ^ meaning of a result
                  -> (forall x. [x] -> (x -> HLOGO (g :+: f) r) -> HLOGO (g :+: f) r) -- ^ meaning of a choice
                  -> HLOGO (NondetF :+: f) a -> HLOGO (g :+: f) r
reinterpretNondet pure_ choose_ = go
  where
    go (Pure a) = pure_ a
    go (Free (Inl (Choose xs k))) = choose_ xs (go . k)
    go (Free (Inr t)) = Free (Inr (fmap go t))

-- | The no-layer 'reinterpretNondet' derived by pinning @g@ to 'VoidF'.
nondetHandler :: (Functor f)
              => (a -> HLOGO f r)
              -> (forall x. [x] -> (x -> HLOGO f r) -> HLOGO f r)
              -> HLOGO (NondetF :+: f) a -> HLOGO f r
nondetHandler pure_ choose_ =
  narrow . reinterpretNondet (widen . pure_) (\xs k -> widen (choose_ xs (narrow . k)))

-- | The standard nondet eliminator: fold every choice into the list of
-- its branches' results, depth-first.
handleNondet :: (Functor f) => HLOGO (NondetF :+: f) a -> HLOGO f [a]
handleNondet = nondetHandler (pure . (:[])) (\xs k -> concat <$> mapM k xs)

-- | The choice-point context switch: at every 'Choose' the turtle is
-- parked; every branch opens and closes with a glide back to it, so the
-- main line resumes at the pre-choice pose.
--
-- Order-sensitive: rewrites that must not touch the restore glides run
-- BEFORE this transform; ones that should style them run after.
parkBranches :: (Functor f, TurtleF :<: f)
             => HLOGO (NondetF :+: f) a -> HLOGO (NondetF :+: f) a
parkBranches = reinterpretNondet pure $ \xs k -> do
  st <- getTurtle
  x <- choose xs
  relocateTo st
  r <- k x
  relocateTo st
  pure r

-- | 'handleNondet' with 'parkBranches': one pen, depth-first, the glides
-- between branches part of the show.
handleNondetPark :: (Functor f, TurtleF :<: f) => HLOGO (NondetF :+: f) a -> HLOGO f [a]
handleNondetPark = handleNondet . parkBranches

-- | Nondet lowered to the kernel's world vocabulary: every candidate
-- splits off a world; when the worlds finish, control returns to the
-- single-world main line with the list of all worlds' results. Sub-world
-- drawings stay, their turtle states are discarded.
handleNondetFork :: HLOGO (NondetF :+: TurtleF) a -> HLOGO (ForkF :+: TurtleF) [a]
handleNondetFork = collect . translateNondetFork

-- | Keep at most n candidate worlds per choose.
handleNondetCappedFork :: Int -> HLOGO (NondetF :+: TurtleF) a -> HLOGO (ForkF :+: TurtleF) [a]
handleNondetCappedFork n = collect . translateCappedFork n

-- | The ready-made independent-stream combination.
handleNondetRandomFork :: (RandomGen g) => g -> HLOGO (NondetF :+: RandomF :+: TurtleF) a -> HLOGO (ForkF :+: TurtleF) [a]
handleNondetRandomFork g = collect . handleRandomFork g . translateNondetFork

-- | Pure syntactic translation: every 'Choose' becomes a kernel 'Fork'
-- node.
translateNondetFork :: (Functor g) => HLOGO (NondetF :+: g) a -> HLOGO (ForkF :+: g) a
translateNondetFork = translateCapFork id

translateCappedFork :: (Functor g) => Int -> HLOGO (NondetF :+: g) a -> HLOGO (ForkF :+: g) a
translateCappedFork n = translateCapFork (take n)

-- | The shared traversal: the cap function picks which candidates get a
-- world ('id' = all, @'take' n@ = the first n).
translateCapFork :: (Functor g) => (forall b. [b] -> [b]) -> HLOGO (NondetF :+: g) a -> HLOGO (ForkF :+: g) a
translateCapFork cap = reinterpretNondet pure (\xs k -> fork (cap (map k xs)))

-- | Single-pick semantics, given the picker: exactly one candidate's
-- continuation ever runs.
--
-- @
-- pickWith randomPick                   -- sampled: a uniform draw
-- narrow . pickWith (pure . head)       -- canonical: always the head
-- @
pickWith :: (Functor f, Functor g)
         => (forall b. [b] -> HLOGO (g :+: f) b) -- ^ answer one choice with one candidate
         -> HLOGO (NondetF :+: f) a -> HLOGO (g :+: f) a
pickWith h = reinterpretNondet pure (\xs k -> h xs >>= k)

-- | Keep one randomly selected candidate at each choice. The pick is
-- interpreted by the 'HLOGO.Effect.Random.randomPick' handler:
--
-- @
-- 'HLOGO.Effect.Random.handleRandom' g . handlePickRandom                       -- one seeded stream
-- 'HLOGO.Effect.Exchange.schedule' (map ('HLOGO.Effect.Random.handleRandom' g . handlePickRandom) ps) -- dice per coroutine
-- @
--
-- An empty candidate list is a program error, not a prune — do not 'guard'
-- under this handler.
handlePickRandom :: (Functor f) => HLOGO (NondetF :+: f) a -> HLOGO (RandomF :+: f) a
handlePickRandom = pickWith pick
  where
    pick :: (Functor f) => [b] -> HLOGO (RandomF :+: f) b
    pick [] = error "handlePickRandom: empty choice"
    pick xs = randomPick xs

-- | Keep the first candidate at each choice.
handlePickFirst :: (Functor f) => HLOGO (NondetF :+: f) a -> HLOGO f a
handlePickFirst = narrow . pickWith pick
  where
    pick :: (Functor f) => [b] -> HLOGO (VoidF :+: f) b
    pick [] = error "handlePickFirst: empty choice"
    pick (x : _) = pure x
