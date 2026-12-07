{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

-- | Continuation replay: capture the rest of the program as a value
-- and replay it in the handler. The handler replays the captured
-- remainder ever smaller and fainter, each replay chained from the
-- previous one's final pose.
module HLOGO.Examples.Replay
  ( spiral
  , spiralReplayDemo
  ) where

import Control.Monad (when)
import HLOGO.Compile (Primitive, hsv, runTurtle)
import HLOGO.Syntax ((:<:), bare)
import HLOGO.DSL
import HLOGO.Effect
  ( ExceptionF
  , exceptionHandler
  , throw
  )

-- | A spiral: one step forward, then a turn whose angle grows by a fixed
-- increment each step, so the curve winds tighter and tighter.
spiral :: (ExceptionF () :<: f, TurtleF :<: f)
       => Int -> Double -> Int -> HLOGO f ()
spiral _ _ 0 = pure ()
spiral captureAt bend n = do
  setColor (hsv 246 0.85 0.8)
  slowForward 4 24
  turn bend
  when (n == captureAt) (throw ())
  spiral captureAt (bend + 0.03) (n - 1)

-- | A small star, drawn after 'spiral' in the same ink color.
star :: (TurtleF :<: f) => HLOGO f ()
star = starburst 7 30

-- | Replay the captured remainder: replay i redraws it at scale
-- @0.9 ^ i@, faded toward white, chained from the previous replay's
-- final pose.
replays :: () -> HLOGO TurtleF () -> HLOGO TurtleF ()
replays () k = mapM_ replay [1 .. 24 :: Int]
  where
    replay i = bare (shrinkAndFade (0.9 ^ i)) k
    shrinkAndFade s = handleSetColor (fade (1 - s)) . handleForward (magnify s)

showContinuation :: () -> HLOGO TurtleF () -> HLOGO TurtleF ()
showContinuation () = bare (handleSetColor (\_ k -> emit (SetColor (hsv 0 0.8 1) ()) >> k)) 

-- | The spiral, its captured remainder is replayed over and over.
spiralReplayDemo :: [Primitive]
spiralReplayDemo =
  runTurtle
    . bare (handleForward (magnify 0.5))
    . exceptionHandler pure replays
    -- . exceptionHandler pure showContinuation
    $ do
      withPenUp (shift (-139) (-384))
      spiral 52 2.8 70
      star
