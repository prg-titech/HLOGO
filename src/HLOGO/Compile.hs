{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE TypeOperators #-}

-- | The kernel: compiles programs into dumb primitive lists. It knows
-- only two instructions — 'TurtleF' (turtle drawing) and 'ForkF' (world
-- forking / scope collection); every other effect is eliminated by
-- handlers before the program arrives here ("HLOGO.Effect").
--
-- World strategies are swappable runners:
--
-- * 'runWorlds': DFS live — worlds unfold one by one, a single cursor
--   teleports between world lines.
-- * 'runBacktrack': DFS + backtrack erasure — dead worlds' lines vanish
--   with 'UndoLines'.
-- * 'runParallel': tick round-robin — all live worlds advance in
--   lockstep, one cursor per world id.
--
-- Output uses mathematical coordinates: origin at canvas center, y up,
-- unit pixels.
module HLOGO.Compile
  ( Primitive (..)
  , ForkF (..)
  , fork
  , collect
  , runTurtle
  , runWorlds
  , runBacktrack
  , runParallel
  , hsv
  ) where

import Control.Monad (msum, when)
import Control.Monad.Free (Free (..), hoistFree)
import Control.Monad.State.Strict (StateT (..), evalStateT, get, put)
import Control.Monad.Writer.Strict (MonadWriter, Writer, execWriter, listen, tell)
import Data.Fixed (mod')
import Data.Monoid (Endo (..))
import HLOGO.Syntax
import HLOGO.DSL
  ( Color (..)
  , Turtle
  , TurtleF (..)
  , TurtleState (..)
  , initialTurtleState
  )
import HLOGO.ListT (ListT (..))

-- | Render primitives — the renderer only needs to understand these.
data Primitive
  = -- | Draw a line segment
    Line
      { x1 :: Double
      , y1 :: Double
      , x2 :: Double
      , y2 :: Double
      , lineColor :: Color
      }
  | -- | A turtle's pose (position + heading). The id identifies the world
    -- line; DFS runners have a single cursor (always 0), the parallel
    -- runner gives each world its own id
    TurtlePose
      { poseId :: Int
      , poseX :: Double
      , poseY :: Double
      , poseHeading :: Double
      }
  | -- | A world ended (completed or pruned): remove its cursor
    Gone { goneId :: Int }
  | -- | Backtrack erasure: undo the most recent n "live" segments
    UndoLines { undoCount :: Int }
  | -- | Frame boundary (produced only by the parallel runner): primitives
    -- between two Ticks belong to the same frame, presented on one screen
    -- by the renderer; non-parallel streams have no Tick, and pacing falls
    -- back to per-line delay
    Tick
  deriving (Eq, Show)

-- | Kernel instructions: world forking and scope collection. Not surface
-- vocabulary — user programs never write them; the eliminators in
-- "HLOGO.Effect" produce them through the 'fork' and 'collect' smart
-- constructors below.
data ForkF k where
  -- | Split the current world into these continuations (empty list = prune:
  -- this world dies)
  Fork :: [k] -> ForkF k
  -- | Scope: run the subprogram's worlds to completion and feed the result
  -- list to the continuation; the main line continues single-threaded with
  -- the state from before entering the scope (sub-world turtle states are
  -- discarded, their drawings stay)
  Collect :: HLOGO (ForkF :+: TurtleF) a -> ([a] -> k) -> ForkF k

instance Functor ForkF where
  fmap f (Fork ks) = Fork (map f ks)
  fmap f (Collect sub k) = Collect sub (f . k)

-- | The unscoped sibling of 'collect': split the current world into
-- these sibling worlds — no fence, no return to a single main line.
fork :: [HLOGO (ForkF :+: g) a] -> HLOGO (ForkF :+: g) a
fork ks = Free (Inl (Fork ks))

-- | Scope combinator: @collect sub@ fences the subprogram; when its worlds
-- finish, the main line resumes with the result list.
collect :: HLOGO (ForkF :+: TurtleF) a -> HLOGO (ForkF :+: TurtleF) [a]
collect sub = Free (Inl (Collect sub Pure))

-- | Interpretation context, one per world (copied wholesale at fork).
data Ctx = Ctx
  { ctxTurtle :: TurtleState
  , ctxWorldId :: Int
  , ctxLastPose :: Maybe (Double, Double, Double)
  }

initialCtx :: Ctx
initialCtx =
  Ctx
    { ctxTurtle = initialTurtleState
    , ctxWorldId = 0
    , ctxLastPose = Nothing
    }

-- | Pure execution of a turtle command: one step, returning (continuation,
-- lines drawn this step), the new context, and this step's primitives.
turtleStep :: TurtleF a -> Ctx -> ((a, Int), Ctx, [Primitive])
turtleStep cmd ctx = case cmd of
  Forward d next ->
    let st = ctxTurtle ctx
        theta = heading st * pi / 180
        x' = posX st + d * sin theta
        y' = posY st + d * cos theta
        st' = st { posX = x', posY = y' }
        drawn = if penIsDown st then 1 else 0
        linePrims = [Line (posX st) (posY st) x' y' (penColor st) | penIsDown st]
        (posePrims, ctx') = withPose ctx st'
     in ((next, drawn), ctx', linePrims ++ posePrims)
  Turn a next ->
    let st = ctxTurtle ctx
        st' = st { heading = heading st + a }
        (posePrims, ctx') = withPose ctx st'
     in ((next, 0), ctx', posePrims)
  PenUp next ->
    ((next, 0), ctx { ctxTurtle = (ctxTurtle ctx) { penIsDown = False } }, [])
  PenDown next ->
    ((next, 0), ctx { ctxTurtle = (ctxTurtle ctx) { penIsDown = True } }, [])
  SetColor col next ->
    ((next, 0), ctx { ctxTurtle = (ctxTurtle ctx) { penColor = col } }, [])
  GetTurtle next ->
    ((next (ctxTurtle ctx), 0), ctx, [])
  where
    withPose c st
      | Just key /= ctxLastPose c =
          ( [TurtlePose (ctxWorldId c) (posX st) (posY st) (heading st)]
          , c { ctxTurtle = st, ctxLastPose = Just key }
          )
      | otherwise = ([], c { ctxTurtle = st })
      where
        key = (posX st, posY st, heading st)

-- | The carrier of the DFS runners: the StateT state is copied per world
-- at fork; ListT over Writer shares one primitive log across worlds in
-- execution order ('HLOGO.ListT'), kept as @Endo [Primitive]@ for O(1)
-- per 'tell'.
type M = StateT Ctx (ListT (Writer (Endo [Primitive])))

emit :: (MonadWriter (Endo [Primitive]) m) => [Primitive] -> m ()
emit ps = tell (Endo (ps ++))

turtleOp :: TurtleF a -> M (a, Int)
turtleOp t = StateT $ \ctx ->
  let (r, ctx', prims) = turtleStep t ctx
   in ListT (emit prims >> pure [(r, ctx')])

-- | Run a multi-world subcomputation to completion, collect the results
-- into a list, and restore the state from before entry (the sub-worlds'
-- primitives stay in the shared log; their turtle states are discarded).
collectM :: M a -> M [a]
collectM (StateT f) = StateT $ \s -> ListT $ do
  pairs <- runListT (f s)
  pure [(map fst pairs, s)]

-- | Unwrap the DFS carrier into the primitive stream.
runM :: M a -> [Primitive]
runM m = appEndo (execWriter (runListT (evalStateT m initialCtx))) []

-- | DFS live runner: worlds unfold one at a time; the cursor crawls along
-- the current world line and teleports back to the fork point when the
-- world ends.
runWorlds :: HLOGO (ForkF :+: TurtleF) a -> [Primitive]
runWorlds prog = runM (interp prog)
  where
    interp :: HLOGO (ForkF :+: TurtleF) a -> M a
    interp (Pure a) = pure a
    interp (Free (Inl (Fork ks))) = msum (map interp ks)
    interp (Free (Inl (Collect sub k))) = collectM (interp sub) >>= interp . k
    interp (Free (Inr t)) = turtleOp t >>= interp . fst

-- | Backtrack-erasure runner: all candidates still run, but lines drawn by
-- dead worlds vanish with 'UndoLines'.
--
-- Death travels up as a **return value** @(Maybe a, net live lines)@
-- (mzero could not carry the line count out). DFS order guarantees the
-- LIFO invariant — whenever a world dies, its exclusively-owned live
-- lines are exactly the tail of the stream — so 'UndoLines' is emitted
-- as soon as a subtree dies completely, before the next candidate starts.
runBacktrack :: HLOGO (ForkF :+: TurtleF) a -> [Primitive]
runBacktrack prog = runM (interp prog)
  where
    interp :: HLOGO (ForkF :+: TurtleF) a -> M (Maybe a, Int)
    interp (Pure a) = pure (Just a, 0)
    interp (Free (Inr t)) = do
      (next, drawn) <- turtleOp t
      (r, n) <- interp next
      pure (r, n + drawn)
    interp (Free (Inl (Fork []))) = pure (Nothing, 0)
    interp (Free (Inl (Fork ks))) = do
      outcomes <- mapM runChild ks
      case concat outcomes of
        [] -> pure (Nothing, 0)
        rs -> msum (map pure rs)
      where
        runChild k = do
          rs <- collectM (interp k)
          let dead = sum [n | (Nothing, n) <- rs]
          when (dead > 0) $ emit [UndoLines dead]
          pure [(Just a, n) | (Just a, n) <- rs]
    interp (Free (Inl (Collect sub k))) = do
      rs <- collectM (interp sub)
      -- the whole sub-scope died, and the death happened before any inner
      -- Fork: the inner level had no chance to erase, so erase here
      let dead = sum [n | (Nothing, n) <- rs]
      when (dead > 0) $ emit [UndoLines dead]
      (r, n) <- interp (k [a | (Just a, _) <- rs])
      pure (r, sum [m | (Just _, m) <- rs] + n)

-- | Parallel runner: tick round-robin scheduling. One round = each live
-- world executes **one** turtle command; all of the round's primitives are
-- closed with a 'Tick' and belong to one frame. Fork takes no round: the
-- parent id dies, child worlds get fresh ids and immediately take their
-- first step within the round.
--
-- Cursor anatomy: only **one resident turtle** (the monadic main line
-- itself, id 0) plus **speculative world cursors** inside collect scopes
-- (id ≥ 1), which emit 'Gone' on completion or pruning. The resident
-- turtle goes invisible while waiting out a scope, resumes single when
-- the scope ends, and **stays on its last stroke** when the program
-- completes.
runParallel :: HLOGO (ForkF :+: TurtleF) a -> [Primitive]
runParallel prog = appEndo (execWriter (evalStateT (parRun False [(0, initialCtx, prog)]) 1)) []

type PS = StateT Int (Writer (Endo [Primitive]))

type Thread b = (Int, Ctx, HLOGO (ForkF :+: TurtleF) b)

-- | Run a batch of worlds in parallel until all finish; return the results
-- (in completion order). Emits a 'Tick' frame boundary at the end of each
-- round; empty frames (a round with only no-primitive commands like
-- setColor/penUp) don't take a beat.
-- speculative: whether these threads are speculative worlds inside a
-- collect scope (Gone on completion); top-level threads don't linger on
-- completion — the turtle stays on its last stroke.
parRun :: Bool -> [Thread b] -> PS [b]
parRun speculative = go []
  where
    go acc [] = pure (reverse acc)
    go acc ts = do
      ((ts', rs), prims) <- listen (stepRound speculative ts)
      when (not (null (appEndo prims []))) $ emit [Tick]
      go (rs ++ acc) ts'

stepRound :: Bool -> [Thread b] -> PS ([Thread b], [b])
stepRound speculative ts = do
  pairs <- mapM (stepThread speculative) ts
  pure (concatMap fst pairs, concatMap snd pairs)

-- | One world takes one step (one turtle command); fork / scope /
-- termination are handled immediately, taking no tick.
stepThread :: Bool -> Thread b -> PS ([Thread b], [b])
stepThread speculative (wid, ctx, prog) = case prog of
  Pure a -> do
    emit [Gone wid | speculative]
    pure ([], [a])
  Free (Inl (Fork [])) -> do
    -- pruning is real death: Gone even at the top level
    emit [Gone wid]
    pure ([], [])
  Free (Inl (Fork [k])) ->
    stepThread speculative (wid, ctx, k)
  Free (Inl (Fork ks)) -> do
    emit [Gone wid]
    nid <- get
    put (nid + length ks)
    pairs <- mapM (stepThread speculative) [(i, ctx { ctxWorldId = i }, k) | (i, k) <- zip [nid ..] ks]
    pure (concatMap fst pairs, concatMap snd pairs)
  Free (Inl (Collect sub k)) -> do
    -- the main-line cursor waits out the scope invisible, then resumes
    -- single with its original state
    emit [Gone wid]
    nid <- get
    put (nid + 1)
    rs <- parRun True [(nid, ctx { ctxWorldId = nid }, sub)]
    stepThread speculative (wid, ctx, k rs)
  Free (Inr t) -> do
    let ((next, _), ctx', prims) = turtleStep t ctx
    emit prims
    pure ([(wid, ctx', next)], [])

-- | Run a pure turtle program: the zero-fork special case, via the DFS
-- kernel.
runTurtle :: Turtle a -> [Primitive]
runTurtle = runWorlds . hoistFree Inr

-- | HSV to RGB. @h@ is hue in degrees (automatically mod 360); @s@ and @v@
-- range over [0,1].
hsv :: Double -> Double -> Double -> Color
hsv h s v = RGB (f r) (f g) (f b)
  where
    hh = (h `mod'` 360) / 60
    c = v * s
    x = c * (1 - abs ((hh `mod'` 2) - 1))
    m = v - c
    (r, g, b)
      | hh < 1 = (c, x, 0)
      | hh < 2 = (x, c, 0)
      | hh < 3 = (0, c, x)
      | hh < 4 = (0, x, c)
      | hh < 5 = (x, 0, c)
      | otherwise = (c, 0, x)
    f w = round ((w + m) * 255)
