{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeOperators #-}

-- | Ant-trail stigmergy: each coroutine is a mobile ant that steers by
-- nearby remembered spots. Unlike "HLOGO.Examples.Automata", the turtle
-- moves with each coroutine rather than serving as a shared brush.
--
-- Each ant carries and reposts a capped list of walked or heard spots.
-- Evicting old spots models evaporation; duplicate spots represent
-- pheromone concentration. The field lives entirely in the message stream.
--
-- Ink reads local crowding: lone scouts cold teal, busy trails amber.
module HLOGO.Examples.Trails
  ( trailsDemo
  ) where

import HLOGO.Compile (Primitive, hsv, runTurtle)
import HLOGO.Syntax ((:<:), (:+:))
import HLOGO.DSL
import HLOGO.Effect.Exchange (ExchangeF, exchange, handleCoop)
import HLOGO.Effect.Random (RandomF, handleRandom, randomR)
import System.Random (mkStdGen)
import Control.Monad (join)

-- | The colony: 150 ants, 250 rounds, one step per ant per round.
agentCount, roundCount :: Int
agentCount = 150

roundCount = 250

stepLen :: Double
stepLen = 2.2

-- | Scattering: each ant leaves the nest at a spot drawn uniformly
-- from a ±spawnRange square around the origin.
spawnRange :: Double
spawnRange = 250

-- | The horizon of an ant's world: it hears posts and smells
-- remembered spots only within this radius.
horizon :: Double
horizon = 30

-- | Crowding: the ink color counts remembered spots within this radius
-- of the ant.
crowdRadius :: Double
crowdRadius = 13

-- | The memory: how many recent spots an ant carries.
memoryCap :: Int
memoryCap = 12

-- | Random wobble per round (degrees), so a scout with no trail to
-- follow meanders rather than walking a straight line.
jitter :: Double
jitter = 7

dist2 :: Point -> Point -> Double
dist2 (xa, ya) (xb, yb) = dx * dx + dy * dy
  where
    dx = xa - xb
    dy = ya - yb

-- | One round of gossip: my position is my freshest spot, then the
-- spots posted within the horizon (my own echo included — an ant smells
-- its own trail too), then my older spots.
learn :: Point -> [Point] -> [[Point]] -> [Point]
learn p mine bag =
  take memoryCap (p : heard ++ mine)
  where
    heard = [ q | qs <- bag , q <- qs , dist2 q p < horizon * horizon ]

-- | The heading from p that faces target: degrees clockwise from
-- north, matching the turtle's convention.
bearing :: Point -> Point -> Double
bearing (px, py) (tx, ty) = atan2 (tx - px) (ty - py) * 180 / pi

-- | What an ant at p with heading h smells: the average of the
-- remembered spots in its forward half-disc, if any. Its own fresh
-- spot (at p exactly) and its trail behind never count.
smellAhead :: Point -> Double -> [Point] -> Maybe Point
smellAhead p@(px, py) h spots =
  case [q | q <- spots, ahead q, dist2 q p < horizon * horizon] of
    [] -> Nothing
    qs ->
      let n = fromIntegral (length qs)
       in Just (sum (map fst qs) / n, sum (map snd qs) / n)
  where
    hr = h * pi / 180
    ahead (qx, qy) = (qx - px) * sin hr + (qy - py) * cos hr > 0

-- | Ink color from local crowding: how many remembered spots lie
-- within crowdRadius of the ant, minus the fresh spot it just dropped
-- under itself (always present).
crowdColor :: Point -> [Point] -> Color
crowdColor p spots =
  hsv 225 (0.25 + 0.7 * t) (0.85 - 0.4 * t)
  where
    crowd = length [q | q <- spots, dist2 q p < crowdRadius * crowdRadius]
    t = min 1 (fromIntegral (max 0 (crowd - 1)) / 8)

-- | One ant: spawn at a random spot facing a random way; each round,
-- post my remembered spots, rebuild them from the gossip I hear, veer
-- toward whatever I smell ahead, draw one step.
agent :: (RandomF :<: f, ExchangeF [Point] :<: f, TurtleF :<: f) => HLOGO f ()
agent = do 
  let randomMove = randomR (- spawnRange, spawnRange) 
  randomR (0, 360) >>= turn
  withPenUp . join $ liftA2 shift randomMove randomMove
  go roundCount []
  where
    go 0 _ = return ()
    go r spots = do
      st <- getTurtle
      let p = pos st
          h = heading st
      bag <- exchange spots
      let field = learn p spots bag
      jit <- randomR (- jitter, jitter)
      turn $ case smellAhead p h field of
                Just c -> bearing p c - h + jit
                Nothing -> jit
      setColor (crowdColor p field)
      forward stepLen
      go (r - 1) field

-- | The colony: one coroutine per ant, dice rolled per ant
-- ('handleRandom' inside — RandomF above ExchangeF, so the scheduler
-- sees only exchanges and turtle calls).
trailsDemo :: Int -> [Primitive]
trailsDemo seed =
  runTurtle . handleCoop $
    ( [ handleRandom (mkStdGen (seed + i)) agent
      | i <- [0 .. agentCount - 1]
      ]
        :: [HLOGO (ExchangeF [Point] :+: TurtleF) ()]
    )
