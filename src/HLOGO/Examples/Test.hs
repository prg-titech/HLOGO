{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeApplications #-}

module HLOGO.Examples.Test
  ( test
  ) where

import HLOGO.Compile (Primitive, runTurtle)
import HLOGO.Syntax (bare)
import HLOGO.DSL

test :: [Primitive]
test = runTurtle . handle $ setColor (RGB 0 0 255) >> polar 4 (forward 50)
  where
    handle = bare (handleTurn (\x k -> emit (Turn x ()) >> k))
    -- handle = bare (handleTurn (\x k -> emit (Turn (0.5 * x) ()) >> k))      
    -- handle = bare (handleTurn (\x _ -> emit (Turn (0.5 * x) ())))          

