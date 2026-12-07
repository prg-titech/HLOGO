{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeOperators #-}

-- | Rule 30 as message-passing coroutines: each cell is a coroutine, each
-- scheduler round is a generation, and each message bag contains its neighbors.
-- The demos vary cell selection, message timing, and coordinate mapping.
module HLOGO.Examples.Automata
  ( automataClassicDemo
  , automataNoisyDemo
  , automataLagDemo
  , automataLagNoisyDemo
  , automataPolarDemo
  , automataPolarLagDemo
  ) where

import Data.Maybe (fromMaybe)
import HLOGO.Compile (Primitive, hsv, runTurtle)
import HLOGO.Syntax ((:<:), (:+:), nested)
import HLOGO.DSL
import HLOGO.Effect.Exchange (ExchangeF, exchange, handleCoop, parkTurtle, scheduleWith)
import HLOGO.Effect
  ( NondetF
  , RandomF
  , choose
  , handlePickFirst
  , handleRandom
  , pickWith
  , randomPick
  , randomR
  )
import System.Random (mkStdGen)

-- | 2px-wide columns, 4px-tall rows from y = 270
cells, generations :: Int
cells = 281

generations = 128

cellWidth, cellHeight :: Double
cellWidth = 2
cellHeight = 4

topY :: Double
topY = 270

type Message = (Int, Bool)

rule30 :: Bool -> Bool -> Bool -> Bool
rule30 l c r = l /= (c || r)

columnColor :: Int -> Color
columnColor i = hsv (195 - 160 * fromIntegral i / fromIntegral (generations - 1)) 0.8 0.85

-- | Draw one cell down the time axis. Each generation paints and posts its
-- state, then computes the next state from the neighbor bag and a 'choose'.
cell :: ( ExchangeF Message :<: f
        , NondetF        :<: f
        , TurtleF        :<: f) 
     => Int -> HLOGO f ()
cell i = do
  withPenUp (shift topY xi >> turn 180)
  go generations (i == center)
  where
    center = cells `div` 2
    xi = fromIntegral (i - center) * cellWidth - cellWidth / 2
    go 0 _ = pure ()
    go g alive = do
          setColor (if alive then columnColor i else RGB 255 255 255)
          forward cellHeight
          bag <- exchange (i, alive)
          alive' <- choose [alive, False]
          let at j = fromMaybe False (lookup j bag)
          go (g - 1) (rule30 (at (i - 1)) alive' (at (i + 1)))

ensemble :: [HLOGO (ExchangeF Message :+: NondetF :+: TurtleF) ()]
ensemble = map cell [0 .. cells - 1]

-- | Keep the first candidate with probability @1 - p@; otherwise choose
-- uniformly from the remaining candidates.
--
-- @
-- handlePickBiased 0  -- always keep the first candidate
-- handlePickBiased 1  -- never keep the first candidate
-- @
handlePickBiased :: (Functor f) => Double -> HLOGO (NondetF :+: f) a -> HLOGO (RandomF :+: f) a
handlePickBiased p = pickWith pick
  where
    pick :: (Functor f) => [b] -> HLOGO (RandomF :+: f) b
    pick [] = error "handlePickBiased: empty choice"
    pick [x] = pure x
    pick (x : rest) = do
      deviate <- (< p) <$> randomR (0, 1)
      if deviate then randomPick rest else pure x

-- | Like 'handleCoop', but continuations receive the previous round's bag.
-- The first round receives an empty bag; the final posts are not delivered.
handleCoopLag :: (Functor f, TurtleF :<: f)
              => [HLOGO (ExchangeF m :+: f) a] -> HLOGO f [a]
handleCoopLag coops = do
  here <- getTurtle
  scheduleWith [] (\old bag -> (old, bag)) (map (parkTurtle here) coops)

-- | Map columns around 360 degrees, with the seed column at the top and the
-- seam at the bottom. Generations increase the radius from @r0@ at rate @beta@.
polarGrid :: Point -> Point
polarGrid (x, y) = (r * cos theta, r * sin theta)
  where
    theta = (theta0 + alpha * x) * pi / 180
    r = r0 + beta * (topY - y)
    -- r = r0 + beta * (y - bottomY)
    --   where bottomY = topY - fromIntegral generations * cellHeight  -- -242
    theta0 = 90
    alpha = 360 / (fromIntegral cells * cellWidth)
    r0 = 40
    beta = 0.47

-- | Apply 'polarGrid' as the turtle's coordinate mapping.
handlePolar :: (Functor g) => HLOGO (g :+: TurtleF) a -> HLOGO (g :+: TurtleF) a
handlePolar = remapTurtle polarGrid

-- | Run the deterministic Rule 30 demo.
automataClassicDemo :: [Primitive]
automataClassicDemo = runTurtle . handlePickFirst . handleCoop $ ensemble

-- | A live cell may die with probability @p@. At @p = 1@, this reduces to Rule 90.
automataNoisyDemo :: Double -> [Primitive]
automataNoisyDemo p = runTurtle
  . handleRandom (mkStdGen 2)
  . handlePickBiased p
  . handleCoop $ ensemble

-- | Deliver messages one generation late, so each row depends on the state
-- from two generations earlier.
automataLagDemo :: [Primitive]
automataLagDemo = runTurtle . handlePickFirst . handleCoopLag $ ensemble

-- | At @p = 1@, the self-report is ignored: odd rows evolve from the seed as
-- Rule 90, while even rows remain dead.
automataLagNoisyDemo :: Double -> [Primitive]
automataLagNoisyDemo p = runTurtle
  . handleRandom (mkStdGen 2)
  . handlePickBiased p
  . handleCoopLag $ ensemble

-- | Run the same cells and messages with polar coordinates.
automataPolarDemo :: [Primitive]
automataPolarDemo = runTurtle
  . handlePickFirst
  . handleCoop
  . map (nested handlePolar)
  $ ensemble

-- | Polar-coordinate version of 'automataLagDemo'.
automataPolarLagDemo :: [Primitive]
automataPolarLagDemo = runTurtle
  . handlePickFirst
  . handleCoopLag
  . map (nested handlePolar)
  $ ensemble
