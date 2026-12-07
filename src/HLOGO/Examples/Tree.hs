{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE TypeApplications #-}

-- | A recursively grown tree with four effect families in one stack:
-- branch angles are chosen ('NondetF'), left turns are budgeted
-- ('StateF', with 'guard' as the pruning shears), leaf sizes are rolled
-- ('RandomF') and thrown ('ExceptionF') to a policy that draws them as
-- squares.
--
-- One tree read three ways: 'treeDemo' threads a single dice stream
-- through the whole depth-first walk; 'treeDemoSwap' eliminates random
-- below the nondet fold, so the dice cell clones at every choice and
-- sibling subtrees mirror each other's leaf sizes; 'treeDemoPar' folds
-- nondet to a walk before the fork translation runs, leaving the
-- parallel runner a single world.
module HLOGO.Examples.Tree
  ( treeDemo
  , treeDemoSwap
  , treeDemoPar
  ) where

import Control.Monad (when)
import HLOGO.Compile (Primitive, runParallel, runBacktrack, runTurtle)
import HLOGO.Syntax ((:+:), (:<:))
import HLOGO.DSL
import HLOGO.Effect
import System.Random (mkStdGen)

square :: (TurtleF :<: f) => Double -> HLOGO f ()
square d = turn (- 45) >> polar 4 (slowForward 10 d)

walkToBottom :: (TurtleF :<: f) => HLOGO f ()
walkToBottom = withPenUp (turn 180 >> forward 250 >> turn 180)

tree :: ( ExceptionF Double :<: f
        , NondetF           :<: f
        , StateF Int        :<: f
        , RandomF           :<: f
        , TurtleF           :<: f) 
     => Int -> Double -> HLOGO f ()
tree 1 len = do
  slowForward 20 len
  n <- randomR (1 , 5)
  throw @Double (10 + 10 * n)

tree d len = do
  slowForward 20 len
  ang <- choose [20, -20]
  when (ang < 0) (modifyState @Int (+ 1))
  getState @Int >>= guard . (< 3)
  turn ang
  tree (d - 1) (len * 0.8)

treeDemo :: [Primitive]
treeDemo = runTurtle
         . handleRandom (mkStdGen 1)
         . handleNondetPark
         . handleState (0 :: Int) 
         . exceptionHandler pure (\x k -> square x >> k)
         $ do
             walkToBottom
             setColor (RGB 34 120 60)
             tree 5 140

treeDemoSwap :: [Primitive]
treeDemoSwap = runTurtle
             . handleNondetPark
             . handleRandom (mkStdGen 1)
             . handleState (0 :: Int) 
             . exceptionHandler pure (\x k -> square x >> k)
             $ do
                 walkToBottom
                 setColor (RGB 34 120 60)
                 tree 5 140

treeDemoPar :: [Primitive]
treeDemoPar = runParallel 
              -- runBacktrack
            . handleNondetRandomFork (mkStdGen 1)
            . handleNondetPark
            . handleState (0 :: Int) 
            . exceptionHandler pure (\x k -> square x >> k)
            $ do
                walkToBottom
                setColor (RGB 34 120 60)
                tree 5 140
