{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeOperators #-}

-- | Diffusion-limited aggregation grown by disposable random-walker
-- coroutines.
--
-- 'growCrystal' owns the anchor field, sends it to walkers each round,
-- absorbs sticking points, and replaces finished walkers. Walkers spawn
-- near the rim and die beyond it, concentrating their short lives where
-- sticking is likely.
--
-- Color is a radial gradient from the seed: indigo heart, ember tips.
module HLOGO.Examples.Frost
  ( frostDemo
  ) where

import Control.Monad (forM_)
import Data.List (minimumBy)
import Data.Ord (comparing)
import HLOGO.Compile (Primitive, hsv, runTurtle)
import HLOGO.Syntax ((:<:))
import HLOGO.DSL
import HLOGO.Effect.Exchange (ExchangeF, Paused (..), exchange, parkTurtle, pauseExchange)
import HLOGO.Effect.Random (RandomF, handleRandom, randomR)
import System.Random (mkStdGen)

-- | The crystal so far: its anchor points, the radius of the farthest
-- one (spawning hugs the rim, killing happens just beyond it), and the
-- anchor count (kept explicitly — it is the stopping criterion, asked
-- once per round).
data Field = Field
  { fAnchors :: [Point]
  , fMaxR :: Double
  , fCount :: Int
  }

-- | One walker step per round: this far, with the heading jittered by
-- up to ±walkJitter degrees — a correlated random walk.
walkStep, walkJitter :: Double
walkStep = 3.5

walkJitter = 38

-- | Sticking: a walker crystallizes when it passes within this
-- distance of any anchor; the bond line it draws is at most this long.
stickDist :: Double
stickDist = 6

-- | The dot drawn at each sticking point: a tiny hexagon, one per
-- anchor, giving the skeleton its texture.
dotSize :: Double
dotSize = 1

-- | Population and budget: 40 concurrent walkers, replaced on death;
-- growth stops at 2600 anchors (radius ≈ 240px — DLA radius grows as
-- N^(1/1.7)) or 30000 rounds, whichever comes first.
population :: Int
population = 40

anchorTarget :: Int
anchorTarget = 2600

maxRounds :: Int
maxRounds = 30000

-- | Spawn circle: this far outside the crystal's rim (capped, so a
-- young crystal doesn't get walkers dropped on top of it), and the
-- kill circle another killMargin beyond — a walker that drifts past it
-- dies without a trace and is replaced.
spawnMargin, killMargin, spawnCap :: Double
spawnMargin = 20

killMargin = 70

spawnCap = 320

-- | The expected final radius, used only by the color gradient.
crystalRadius :: Double
crystalRadius = 240

-- | The seed cluster: a tiny ring of anchors around the origin, so
-- nucleation doesn't wait for a lucky walker to graze a single point.
seedAnchors :: [Point]
seedAnchors =
  [ (seedR * sin a, seedR * cos a) | k <- [0 .. 7 :: Int], let a = fromIntegral k * pi / 4 ]
  where
    seedR = 7

dist2 :: Point -> Point -> Double
dist2 (xa, ya) (xb, yb) = dx * dx + dy * dy
  where
    dx = xa - xb
    dy = ya - yb

radius :: Point -> Double
radius p = sqrt (dist2 p (0, 0))

radiusColor :: Double -> Color
radiusColor r = hsv (215 - 170 * min 1 (r / crystalRadius)) 0.75 0.92

-- | The nearest anchor within sticking distance, if any.
nearestAnchor :: [Point] -> Point -> Maybe Point
nearestAnchor anchors p =
  case [a | a <- anchors, dist2 a p < stickDist * stickDist] of
    [] -> Nothing
    near -> Just (minimumBy (comparing (dist2 p)) near)

-- | One walker's life: spawn on the rim circle facing inward, then
-- wander — jitter, step, post my position (ignored; the bag is what
-- matters), check the crystal. A hit ends the walk: bond to the anchor,
-- mark the spot, return the sticking point.
walker
  :: (RandomF :<: f, ExchangeF Point :<: f, TurtleF :<: f)
  => Double -> Double -> HLOGO f (Maybe Point)
walker spawnR killR = do
  a0 <- randomR (0, 360)
  penUp
  turn a0
  forward spawnR
  turn 180
  loop
  where
    loop = do
      j <- randomR (- walkJitter, walkJitter)
      turn j
      forward walkStep
      st <- getTurtle
      let p = (posX st, posY st)
      if radius p > killR
        then pure Nothing
        else do
          anchors <- exchange p
          case nearestAnchor anchors p of
            Nothing -> loop
            Just a -> stick st p a
    stick st p a = do
      penDown
      setColor (radiusColor (radius p))
      polygon 6 dotSize
      turn (atan2 (fst a - fst p) (snd a - snd p) * 180 / pi - heading st)
      forward (sqrt (dist2 p a))
      penUp
      pure (Just p)

-- | Draw a seed dot without inking the move to it.
drawSeed :: (TurtleF :<: f) => Point -> HLOGO f ()
drawSeed p = do
  st <- getTurtle
  let dx = fst p - posX st
      dy = snd p - posY st
  penUp
  turn (atan2 dx dy * 180 / pi - heading st)
  forward (sqrt (dx * dx + dy * dy))
  penDown
  setColor (radiusColor (radius p))
  polygon 6 dotSize
  penUp

-- | The physics engine: a respawning scheduler over 'pauseExchange'.
-- Each round absorbs finishers' sticking points into the field, projects
-- the fresh field into every waiting walker's bag, and replaces every
-- finisher. Growth stops at 'anchorTarget' anchors or 'maxRounds'.
growCrystal :: Int -> Field -> HLOGO TurtleF Field
growCrystal seed field0 = go field0 0 0 []
  where
    go field roundNo nextIdx waiting
      | roundNo >= maxRounds || fCount field >= anchorTarget = pure field
      | otherwise = do
          (results, waiting') <- runRound [] waiting
          let field' = foldl absorb field (reverse results)
              need = population - length waiting'
              fresh =
                [ parkTurtle initialTurtleState (spawn field' i)
                | i <- [nextIdx .. nextIdx + need - 1]
                ]
          go field' (roundNo + 1) (nextIdx + need) $
            [k (fAnchors field') | k <- waiting'] ++ fresh
    absorb f Nothing = f
    absorb f (Just p) =
      Field (p : fAnchors f) (max (fMaxR f) (radius p)) (fCount f + 1)
    -- Dice rolled per walker ('handleRandom' inside 'spawn'), so
    -- RandomF sits above ExchangeF and the scheduler sees only
    -- exchanges and turtle calls.
    spawn f i =
      handleRandom (mkStdGen (seed + i)) (walker spawnR killR)
      where
        spawnR = min spawnCap (fMaxR f + spawnMargin)
        killR = fMaxR f + killMargin
    -- Finishers collect in reverse order; waiters resume with the next bag.
    runRound done [] = pure (done, [])
    runRound done (prog : rest) = do
      status <- pauseExchange prog
      case status of
        Done a -> runRound (a : done) rest
        Waiting _ k -> do
          (done', waiting') <- runRound done rest
          pure (done', k : waiting')

frostDemo :: Int -> [Primitive]
frostDemo seed = runTurtle $ do
  forM_ seedAnchors drawSeed
  growCrystal seed (Field seedAnchors 7 (length seedAnchors))
