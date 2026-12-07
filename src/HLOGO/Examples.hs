-- | Registry of named examples and their primitive streams.
module HLOGO.Examples
  ( examples
  ) where

import HLOGO.Compile (Primitive)
import HLOGO.Examples.Automata
  ( automataClassicDemo
  , automataLagDemo
  , automataLagNoisyDemo
  , automataNoisyDemo
  , automataPolarDemo
  , automataPolarLagDemo
  )
import HLOGO.Examples.Frost (frostDemo)
import HLOGO.Examples.Replay (spiralReplayDemo)
import HLOGO.Examples.Test (test)
import HLOGO.Examples.Trails (trailsDemo)
import HLOGO.Examples.Tree (treeDemo, treeDemoSwap, treeDemoPar)
import HLOGO.Examples.Weave (meshDemo, meshDemo', weaveDemo)

examples :: [(String, [Primitive])]
examples =
  [ ("tree", treeDemo)                    -- One shared random stream through depth-first branching.
  , ("treeswap", treeDemoSwap)            -- Random state is cloned at each branch.
  , ("treepar", treeDemoPar)              -- Parallel runner with branching handled before forking.
  , ("spiral", spiralReplayDemo)          -- Replays the captured spiral continuation.
  , ("weave", weaveDemo)                  -- Two coroutine directions, yielding once per band.
  , ("mesh", meshDemo)                    -- Two directions, yielding once per thread.
  , ("mesh2", meshDemo')                  -- Sequential, no-yield mesh baseline.
  , ("automata", automataClassicDemo)     -- Synchronous Rule 30.
  , ("erosion", automataNoisyDemo 0.5)    -- Noisy Rule 30 with a shared random stream.
  , ("lag", automataLagDemo)              -- Rule 30 with one-round-late messages.
  , ("decay", automataLagNoisyDemo 0.5)   -- Lagged automaton with noisy self-selection.
  , ("polar", automataPolarDemo)           -- Rule 30 mapped to polar coordinates.
  , ("polarlag", automataPolarLagDemo)     -- Polar automaton with lagged messages.
  , ("trails", trailsDemo 2)              -- Ant colony with per-ant random streams.
  , ("frost", frostDemo 42)               -- Diffusion-limited crystal growth.
  , ("test", test)                        -- Small turtle-rewrite playground.
  ]
