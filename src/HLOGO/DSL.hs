{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TypeOperators #-}

-- | The turtle vocabulary: drawing instructions as 'HLOGO' smart
-- constructors (polymorphic over the functor — they mix into any effect
-- stack), sugar and shape combinators built from them, and the
-- rewrites for reinterpreting programs from userland: the stateless
-- interception machinery ('handleTurtle' family) and the stateful
-- coordinate remap ('remapTurtle'). Loops and conditionals come
-- straight from "Control.Monad" ('replicateM_', 'forM_', …).
module HLOGO.DSL
  ( -- * Types
    HLOGO
  , Turtle
  , TurtleF (..)
  , Color (..)
  , TurtleState (..)
  , initialTurtleState
  , pos
  , Point
    -- * Instructions
  , forward
  , slowForward
  , turn
  , penUp
  , penDown
  , setColor
  , getTurtle
    -- * Derived sugar
  , left
  , right
  , back
  , shift
  , leaning
  , withPenUp
  , relocateTo
    -- * Shape combinators
  , arc
  , circle
  , polar
  , polygon
  , ray
  , starburst
  , separatedBy
    -- * Colors
  , lerpColor
    -- * Rewrites
  , handleTurtle
  , emitTurtle
  , emit
  , handleForward
  , magnify
  , handleTurn
  , handleSetColor
  , fade
  , remapTurtle
  ) where

import Control.Monad.Free (Free (..), liftF)
import Control.Monad ( replicateM_, when )
import Data.Word (Word8)
import HLOGO.Syntax (HLOGO, (:+:) (..), (:<:) (..))
import Data.List (intersperse)

-- | Pen color, 8-bit RGB.
data Color = RGB Word8 Word8 Word8
  deriving (Eq, Show)

-- | The full turtle state: position, heading, pen state and color.
-- Heading in degrees, 0 faces north (+y), increasing clockwise; unit
-- pixels.
data TurtleState = TurtleState
  { posX :: Double
  , posY :: Double
  , heading :: Double
  , penIsDown :: Bool
  , penColor :: Color
  }
  deriving (Eq, Show)

-- | The state every program starts in: at the origin, facing north,
-- black pen down.
initialTurtleState :: TurtleState
initialTurtleState = TurtleState 0 0 0 True (RGB 0 0 0)

pos :: TurtleState -> (Double, Double)
pos s = (posX s, posY s)

-- | A point in the plane.
type Point = (Double, Double)

data TurtleF next
  = Forward Double next      -- ^ move forward (negative = backward), in pixels
  | Turn Double next         -- ^ turn right (negative = left)
  | PenUp next               -- ^ pen up: move without drawing
  | PenDown next             -- ^ pen down
  | SetColor Color next      -- ^ set pen color
  | GetTurtle (TurtleState -> next) -- ^ read the current turtle state
  deriving (Functor)

-- | A turtle-only HLOGO program.
type Turtle a = HLOGO TurtleF a

forward :: (TurtleF :<: f) => Double -> HLOGO f ()
forward d = liftF (inj (Forward d ()))

-- | Forward in n equal steps: the line grows segment by segment instead
-- of appearing at once (pacing). Each segment is stroked separately, so
-- round line caps paint every joint twice — a darker dot; on wide solid
-- bands, prefer a single 'forward'.
slowForward :: (TurtleF :<: f) => Int -> Double -> HLOGO f ()
slowForward n len = replicateM_ n $ forward (len / fromIntegral n)

turn :: (TurtleF :<: f) => Double -> HLOGO f ()
turn a = liftF (inj (Turn a ()))

penUp :: (TurtleF :<: f) => HLOGO f ()
penUp = liftF (inj (PenUp ()))

penDown :: (TurtleF :<: f) => HLOGO f ()
penDown = liftF (inj (PenDown ()))

setColor :: (TurtleF :<: f) => Color -> HLOGO f ()
setColor c = liftF (inj (SetColor c ()))

-- | Read the current turtle state from the kernel; emits no drawing
-- primitives.
getTurtle :: (TurtleF :<: f) => HLOGO f TurtleState
getTurtle = liftF (inj (GetTurtle id))

-- | Turn left.
left :: (TurtleF :<: f) => Double -> HLOGO f ()
left = turn . negate

right :: (TurtleF :<: f) => Double -> HLOGO f ()
right = turn

-- | Move backward.
back :: (TurtleF :<: f) => Double -> HLOGO f ()
back = forward . negate

-- | Move by (dx, dy) in the turtle's own frame: dx ahead, dy to its
-- right; the heading is restored afterwards.
shift :: (TurtleF :<: f) => Double -> Double -> HLOGO f ()
shift dx dy = forward dx >> turn 90 >> forward dy >> turn (-90)

-- | Run body leaning a degrees to the right of the current heading
-- (negative = left); the heading is restored afterwards. Position is
-- whatever body leaves.
leaning :: (TurtleF :<: f) => Double -> HLOGO f () -> HLOGO f ()
leaning a body = turn a >> body >> turn (-a)

-- | A journey without ink: pen up for the trip, pen down at the end.
withPenUp :: (TurtleF :<: f) => HLOGO f () -> HLOGO f ()
withPenUp body = penUp >> body >> penDown

-- | Glide to a parked turtle state: pen up, turn onto the bearing, move,
-- turn onto the target heading, then restore color and pen. The journey
-- is emitted as ordinary turtle commands, so it stays visible on screen.
relocateTo :: (TurtleF :<: f) => TurtleState -> HLOGO f ()
relocateTo to = do
  from <- getTurtle
  if from == to then pure () else glide from to

-- | The glide proper, with both endpoints in hand.
glide :: (TurtleF :<: f) => TurtleState -> TurtleState -> HLOGO f ()
glide from to = do
  when (penIsDown from) penUp
  when moved (turn (bearing - heading from) >> forward dist)
  when (abs (heading to - afterMove) > eps) (turn (heading to - afterMove))
  when (penColor from /= penColor to) (setColor (penColor to))
  when (penIsDown to) penDown
  where
    dx = posX to - posX from
    dy = posY to - posY from
    dist = sqrt (dx * dx + dy * dy)
    -- heading 0 faces north, clockwise positive: dx = d * sin h, dy = d * cos h
    bearing = atan2 dx dy * 180 / pi
    afterMove = if moved then bearing else heading from
    moved = dist > eps
    eps = 1e-9

-- | An arc: n small steps, turning t degrees after each (negative t
-- curves left). The turtle ends n * t degrees further turned.
arc :: (TurtleF :<: f) => Int -> Double -> Double -> HLOGO f ()
arc n s t = replicateM_ n (forward s >> turn t)


circle :: (TurtleF :<: f) => Int -> Double -> HLOGO f ()
circle n r = do
  withPenUp $ shift 0 (-r)
  let a = 2 * 3.14159 * r / fromIntegral n
  arc n a (360 / fromIntegral n)
  withPenUp $ shift 0 r

-- | Repeat a stroke n times around the current point, turning 360\/n
-- after each repetition — the heading lands back where it started.
polar :: (TurtleF :<: f) => Int -> HLOGO f () -> HLOGO f ()
polar n body = replicateM_ n (body >> turn (360 / fromIntegral n))

-- | A regular n-gon of the given side length: 'polar' whose stroke is
-- one straight side.
polygon :: (TurtleF :<: f) => Int -> Double -> HLOGO f ()
polygon n side = polar n (forward side)

-- | Out and back along the same line: draw to d ahead, then return to
-- the start. Position and heading are untouched.
ray :: (TurtleF :<: f) => Double -> HLOGO f ()
ray d = forward d >> back d

-- | n rays of the given length, fanned evenly around the current point.
starburst :: (TurtleF :<: f) => Int -> Double -> HLOGO f ()
starburst n len = polar n (ray len)

-- | n strokes with a spacer between them: the spacer runs n - 1 times,
-- only ever between two strokes.
separatedBy :: (Monad m) => m () -> Int -> m () -> m ()
separatedBy sep n body = sequence_ (intersperse sep (replicate n body))

-- | Blend two colors: t = 0 is the first, t = 1 the second.
lerpColor :: Color -> Color -> Double -> Color
lerpColor (RGB r1 g1 b1) (RGB r2 g2 b2) t = RGB (f r1 r2) (f g1 g2) (f b1 b2)
  where
    f :: Word8 -> Word8 -> Word8
    f a b = round (fromIntegral a + (fromIntegral b - fromIntegral a) * t)

-- | The deep handler for turtle calls — interception, not elimination:
--
-- @
-- pass through:     emitTurtle
-- rewrite one call: \\(Forward d k) -> emitTurtle (Forward (s * d) k)
-- drop the call:    \\(SetColor _ k) -> k
-- @
--
-- Smart constructors cannot be used in the user function (':<:' is
-- ambiguous at an abstract @g@) — re-emit with 'emitTurtle', build
-- multi-node fragments by sequencing 'emit' steps. A rewrite polymorphic
-- in the answer type cannot truncate the program; one at a known answer
-- type (@()@ for a drawing) may drop the continuation, ending the
-- program at that call. The traversal crosses Fork nodes but stops at
-- Collect scopes.
handleTurtle :: (Functor g)
             => (TurtleF (HLOGO (g :+: TurtleF) a) -> HLOGO (g :+: TurtleF) a)
             -> HLOGO (g :+: TurtleF) a -> HLOGO (g :+: TurtleF) a
handleTurtle _ (Pure r) = Pure r
handleTurtle h (Free (Inr t)) = h (fmap (handleTurtle h) t)
handleTurtle h (Free (Inl gl)) = Free (Inl (fmap (handleTurtle h) gl))

-- | Emit one turtle call with an already-handled continuation.
emitTurtle :: TurtleF (HLOGO (g :+: TurtleF) a) -> HLOGO (g :+: TurtleF) a
emitTurtle t = Free (Inr t)

-- | Lift one turtle call as a monadic step for building rewrite
-- fragments:
--
-- @
-- emit (Forward d ()) >> emit (PenUp ()) >> k
-- @
emit :: TurtleF a -> HLOGO (g :+: TurtleF) a
emit = emitTurtle . fmap Pure

-- | Handler for 'forward'
--
-- @
-- handleForward (magnify s)                                -- scale every step
-- handleForward (\d k -> emit (Forward d ()) >> sag >> k)  -- drift
-- @
handleForward :: (Functor g)
              => (Double -> HLOGO (g :+: TurtleF) a -> HLOGO (g :+: TurtleF) a)
              -> HLOGO (g :+: TurtleF) a -> HLOGO (g :+: TurtleF) a
handleForward f = handleTurtle $ \case
  Forward d k -> f d k
  node -> emitTurtle node

-- | The stock 'handleForward' rewrite: scale every forward step by s;
-- turns, colors and pen pass through untouched.
magnify :: (Functor g) => Double -> Double -> HLOGO (g :+: TurtleF) a -> HLOGO (g :+: TurtleF) a
magnify s d k = emit (Forward (s * d) ()) >> k

-- | Handler for 'turn'
--
-- @
-- handleTurn (\a k -> emit (Turn (s * a) ()) >> k)    -- dampen
-- handleTurn (\a k -> emit (Turn a ()) >> sway >> k)  -- wobble
-- handleTurn (\a _ -> emit (Turn (s * a) ()))         -- truncate, at answer type ()
-- @
handleTurn :: (Functor g)
           => (Double -> HLOGO (g :+: TurtleF) a -> HLOGO (g :+: TurtleF) a)
           -> HLOGO (g :+: TurtleF) a -> HLOGO (g :+: TurtleF) a
handleTurn f = handleTurtle $ \case
  Turn a k -> f a k
  node -> emitTurtle node

-- | Handler for 'setColor'
--
-- @
-- handleSetColor (fade f)                        -- wash every color toward white
-- handleSetColor (\c k -> emit (SetColor c ()) >> sparkle >> k)  -- accent
-- @
handleSetColor :: (Functor g)
               => (Color -> HLOGO (g :+: TurtleF) a -> HLOGO (g :+: TurtleF) a)
               -> HLOGO (g :+: TurtleF) a -> HLOGO (g :+: TurtleF) a
handleSetColor f = handleTurtle $ \case
  SetColor c k -> f c k
  node -> emitTurtle node

-- | The stock 'handleSetColor' rewrite: fade every color toward white by
-- fraction f (0 = unchanged); movement, turns and pen pass through
-- untouched.
fade :: (Functor g) => Double -> Color -> HLOGO (g :+: TurtleF) a -> HLOGO (g :+: TurtleF) a
fade f c k = emit (SetColor (lerpColor c (RGB 255 255 255) f) ()) >> k

-- | The stateful rewrite: the program draws in a LOGICAL Cartesian
-- plane; the handler owns the logical turtle state and remaps every
-- stroke's endpoints through @f@, emitting physical turtle calls for
-- the kernel. 'getTurtle' answers the logical state, so a consumer
-- that parks the turtle ('relocateTo') works in logical coordinates.
-- The logical kinematics (heading 0 faces north, clockwise positive)
-- are re-run here; the kernel turtle only ever sees physical
-- coordinates.
remapTurtle :: (Functor g)
            => (Point -> Point)
            -> HLOGO (g :+: TurtleF) a -> HLOGO (g :+: TurtleF) a
remapTurtle f prog = setUp >> go initialTurtleState b0 prog
  where
    (b0, d0) = bearingDist (0, 0) (f (pos initialTurtleState))
    -- place the kernel turtle on the remapped logical origin: pen up
    -- for the trip, so the invariant physical = f logical never inks
    setUp =
      emit (PenUp ()) >> emit (Turn b0 ()) >> emit (Forward d0 ()) >> emit (PenDown ())
    go :: (Functor g) => TurtleState -> Double -> HLOGO (g :+: TurtleF) a -> HLOGO (g :+: TurtleF) a
    go _ _ (Pure a) = Pure a
    go ls ph (Free (Inl gl)) = Free (Inl (fmap (go ls ph) gl))
    go ls ph (Free (Inr t)) = case t of
      -- both endpoints remapped; the emitted turn aims at the target
      -- bearing, so a logical 'turn' alone emits nothing physical
      Forward d k ->
        let ls' = advance ls d
            (b, dist) = bearingDist (f (pos ls)) (f (pos ls'))
        in emit (Turn (b - ph) ()) >> emit (Forward dist ()) >> go ls' b k
      Turn a k -> go ls { heading = heading ls + a } ph k
      PenUp k -> emit (PenUp ()) >> go ls { penIsDown = False } ph k
      PenDown k -> emit (PenDown ()) >> go ls { penIsDown = True } ph k
      SetColor c k -> emit (SetColor c ()) >> go ls { penColor = c } ph k
      GetTurtle k -> go ls ph (k ls)
    -- the logical forward step, same convention as the kernel's
    advance s d =
      s { posX = posX s + d * sin t, posY = posY s + d * cos t }
      where
        t = heading s * pi / 180
    -- turtle-convention bearing (0 = north, clockwise) and distance
    bearingDist (xa, ya) (xb, yb) =
      (atan2 (xb - xa) (yb - ya) * 180 / pi, sqrt (dx * dx + dy * dy))
      where
        dx = xb - xa
        dy = yb - ya
