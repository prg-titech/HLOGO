{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeOperators #-}

-- | Two coroutine directions share one turtle, each drawing in its own
-- heading. 'weave' yields once per band; 'mesh' yields once per thread,
-- making the round-robin order visible as a diagonal in the cloth.
module HLOGO.Examples.Weave
  ( weaveDemo
  , meshDemo
  , meshDemo'
  ) where

import HLOGO.Compile (Primitive, hsv, runTurtle)
import HLOGO.Syntax ((:<:))
import HLOGO.DSL
import HLOGO.Effect.Exchange (YieldF, handleYield, yield)

-- | One side of the banded cloth, weaving in heading @h@: jump (pen
-- up) to the first thread of the first band — parked half a band
-- beyond its grid line, so the band weaves centered on it — then one
-- band per turn.
weave :: (YieldF :<: f, TurtleF :<: f) => Color -> Double -> HLOGO f ()
weave color h = do
  setColor color
  turn h
  withPenUp (shift (- (width / 2)) ((width + bandWidth) / 2))
  separatedBy (stepOver bandGap) bands band
  where
    -- One band of threads, followed by a yield.
    band :: (YieldF :<: f, TurtleF :<: f) => HLOGO f ()
    band = separatedBy (stepOver threadPitch) threadsPerBand (slowForward 20 width) >> yield

    -- Return along the edge and shift sideways to the next thread.
    stepOver :: (TurtleF :<: f) => Double -> HLOGO f ()
    stepOver d = withPenUp (shift (-width) (- d))

    bands = 21
    bandPitch = 34
    threadsPerBand = 12
    threadPitch = 2
    bandWidth = fromIntegral (threadsPerBand - 1) * threadPitch
    bandGap = bandPitch - bandWidth
    width = fromIntegral (bands - 1) * bandPitch

-- | The shared body of the mesh twins: the threads and lane steps, with
-- @sep@ closing each thread.
meshWith :: (TurtleF :<: f) => HLOGO f () -> Color -> Double -> HLOGO f ()
meshWith sep color h = do
  setColor color
  turn h
  withPenUp (shift (-half) half)
  separatedBy nextLane threads (slowForward 20 width >> sep)
  where
    -- Return along the edge and shift one thread over.
    nextLane :: (TurtleF :<: f) => HLOGO f ()
    nextLane = withPenUp (shift (-width) (-spacing))
    threads = 9
    spacing = 4
    half = width / 2
    width = fromIntegral (threads - 1) * spacing

-- | One side of the open cloth, weaving in heading @h@: one thread per
-- turn.
mesh :: (YieldF :<: f, TurtleF :<: f) => Color -> Double -> HLOGO f ()
mesh = meshWith yield

-- | 'mesh' without turn-taking — the inline baseline of the pair.
mesh' :: (TurtleF :<: f) => Color -> Double -> HLOGO f ()
mesh' = meshWith (pure ())

weaveDemo :: [Primitive]
weaveDemo = runTurtle . handleYield $
    [ weave (hsv 195 0.8 0.85) 90 , weave (hsv 35 0.85 0.9) 180 ]

meshDemo :: [Primitive]
meshDemo = runTurtle . handleYield $
    [ mesh (hsv 195 0.8 0.85) 90 , mesh (hsv 35 0.85 0.9) 180 ]

meshDemo' :: [Primitive]
meshDemo' = runTurtle $ do
    t <- getTurtle
    mesh' (hsv 195 0.8 0.85) 90 
    relocateTo t
    mesh' (hsv 35 0.85 0.9) 180 
