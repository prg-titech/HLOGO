{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeOperators #-}

-- | Synchronous exchange and cooperative scheduling

module HLOGO.Effect.Exchange
  ( ExchangeF (..)
  , exchange
  , YieldF
  , yield
  , Paused (..)
  , shallowExchangeHandler
  , pauseExchange
  , deliver
  , reinterpretExchange
  , exchangeHandler
  , scheduleWith
  , schedule
  , parkAround
  , parkTurtle
  , handleYield
  , handleCoop
  ) where

import Control.Monad.Free (Free (..), liftF)
import HLOGO.Syntax
import HLOGO.DSL
  ( TurtleF
  , TurtleState
  , getTurtle
  , relocateTo
  )

-- | Posted message and continuation waiting for the round's message bag.
data ExchangeF m k = Exchange m ([m] -> k)
  deriving (Functor)

-- | Post a message and await the round's message bag.
exchange :: (ExchangeF m :<: f) => m -> HLOGO f [m]
exchange m = liftF (inj (Exchange m id))

-- | Message-free exchange, used for cooperative yielding.
type YieldF = ExchangeF ()

-- | Yield to the scheduler.
yield :: (YieldF :<: f) => HLOGO f ()
yield = exchange () >> pure ()

-- | Coroutine status: either a result or a posted message and its resumption.
data Paused m g a
  = Done a
  | Waiting m ([m] -> HLOGO (ExchangeF m :+: g) a)

-- | Shallow handlers stop at the first 'Exchange'.
-- The clauses work in @g :+: f@: they may introduce their own effects in @g@.
shallowExchangeHandler :: (Functor f, Functor g)
                       => (a -> HLOGO (g :+: f) r)                                         -- ^ meaning of completion
                       -> (m -> ([m] -> HLOGO (ExchangeF m :+: f) a) -> HLOGO (g :+: f) r) -- ^ meaning of a suspension
                       -> HLOGO (ExchangeF m :+: f) a -> HLOGO (g :+: f) r
shallowExchangeHandler done waiting = go
  where
    go (Pure a) = done a
    go (Free (Inl (Exchange msg k))) = waiting msg k
    go (Free (Inr t)) = Free (Inr (fmap go t))

-- | Reify one program's first suspension as a 'Paused' value.
pauseExchange :: (Functor g) => HLOGO (ExchangeF m :+: g) a -> HLOGO g (Paused m g a)
pauseExchange = narrow . shallowExchangeHandler (pure . Done) (\msg k -> pure (Waiting msg k))

-- | Deep 'ExchangeF' handlers.
--
-- @
-- pass through:     \msg k -> exchange msg >>= k
-- rewrite the post: \msg k -> exchange (f msg) >>= k
-- filter the bag:   \msg k -> exchange msg >>= k . f   — 'deliver'
-- splice a switch:  \msg k -> park >> exchange msg >>= \bag -> restore >> k bag
-- @
--
-- The clauses work in @g :+: f@: they may introduce their own effects
-- in @g@ on top of the program's remaining stack @f@.
reinterpretExchange :: (Functor f, Functor g)
                    => (a -> HLOGO (g :+: f) r)                               -- ^ meaning of a result
                    -> (m -> ([m] -> HLOGO (g :+: f) r) -> HLOGO (g :+: f) r) -- ^ meaning of a post
                    -> HLOGO (ExchangeF m :+: f) a -> HLOGO (g :+: f) r
reinterpretExchange pure_ post_ = go
  where
    go (Pure a) = pure_ a
    go (Free (Inl (Exchange msg k))) = post_ msg (go . k)
    go (Free (Inr t)) = Free (Inr (fmap go t))

-- | Rewrite every bag: the continuation receives
-- @f bag@ where the round would have delivered @bag@:
--
-- @
-- deliver (const [])  -- deaf: hear nothing
-- deliver (take 1)    -- hear only the round's first post
-- @
deliver :: (Functor g)
        => ([m] -> [m])
        -> HLOGO (ExchangeF m :+: g) a -> HLOGO (ExchangeF m :+: g) a
deliver f = reinterpretExchange pure $ \msg k -> exchange msg >>= k . f

-- | The no-layer 'reinterpretExchange' derived by pinning @g@ to 'VoidF':
--
-- @
-- exchangeHandler pure (\msg k -> k [msg])  -- every post echoes back to its sender
-- exchangeHandler pure (\_  k -> k [])      -- deaf: hear nothing
-- @
exchangeHandler :: (Functor f)
                => (a -> HLOGO f r)
                -> (m -> ([m] -> HLOGO f r) -> HLOGO f r)
                -> HLOGO (ExchangeF m :+: f) a -> HLOGO f r
exchangeHandler pure_ post_ = 
  narrow . reinterpretExchange (widen . pure_) (\msg k -> widen (post_ msg (narrow . k)))

-- | Drive rounds and choose which bag waiting continuations receive.
-- The delivery function also updates its carried state from each fresh bag.
--
-- @
-- scheduleWith () (\()  bag -> (bag, ()))   -- hear the fresh bag: 'schedule'
-- scheduleWith [] (\old bag -> (old, bag))  -- hear last round's bag
-- @
scheduleWith :: (Functor g)
             => s                        -- ^ delivery state
             -> (s -> [m] -> ([m], s))   -- ^ from state and fresh bag: (bag to hear, new state)
             -> [HLOGO (ExchangeF m :+: g) a] -> HLOGO g [a]
scheduleWith s0 delivery = loop s0 []
  where
    loop _ done [] = pure (reverse done)
    loop s done progs = do
      (done', waiting, bag) <- runRound done progs
      let (out, s') = delivery s bag
      loop s' done' [k out | k <- waiting]

-- | Run coroutines round-robin, ending each turn at an 'exchange'.
-- Each round has two phases:
--
-- * run: advance each coroutine in queue order to its next exchange
--   ('pauseExchange'); its posted message joins the bag;
-- * deliver: every waiting continuation receives the SAME bag.
schedule :: (Functor g) => [HLOGO (ExchangeF m :+: g) a] -> HLOGO g [a]
schedule = scheduleWith () (\() bag -> (bag, ()))

-- | Advance each coroutine to its next exchange. Finishers return results;
-- suspended coroutines resume next round with the delivered bag.
runRound :: (Functor g)
         => [a]
         -> [HLOGO (ExchangeF m :+: g) a]
         -> HLOGO g ([a], [[m] -> HLOGO (ExchangeF m :+: g) a], [m])
runRound done [] = pure (done, [], [])
runRound done (prog : rest) = do
  status <- pauseExchange prog
  case status of
    Done a -> runRound (a : done) rest
    Waiting msg k -> do
      (done', waiting, bag) <- runRound done rest
      pure (done', k : waiting, msg : bag)

-- | Save the physical turtle state at each suspension and glide back to it
-- before resuming the coroutine.
--
-- The first turn is not wrapped; use 'parkTurtle' to park it initially.
parkAround :: (Functor f, TurtleF :<: f)
           => HLOGO (ExchangeF m :+: f) a -> HLOGO (ExchangeF m :+: f) a
parkAround = reinterpretExchange pure $ \msg k -> do
  parked <- getTurtle
  bag <- exchange msg
  relocateTo parked
  k bag

-- | Apply 'parkAround' after first gliding to the given state.
parkTurtle :: (Functor f, TurtleF :<: f)
           => TurtleState -> HLOGO (ExchangeF m :+: f) a -> HLOGO (ExchangeF m :+: f) a
parkTurtle p0 prog = relocateTo p0 >> parkAround prog

-- | Run coroutines on one physical turtle, parking each at the entry state.
handleCoop :: (Functor f, TurtleF :<: f)
           => [HLOGO (ExchangeF m :+: f) a] -> HLOGO f [a]
handleCoop coops = do
  here <- getTurtle
  schedule (map (parkTurtle here) coops)

handleYield :: (Functor f, TurtleF :<: f) => [HLOGO (YieldF :+: f) a] -> HLOGO f [a]
handleYield = handleCoop
