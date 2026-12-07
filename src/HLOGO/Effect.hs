-- | Composable effects with user-defined handlers. Each effect and its
-- eliminators live together in a submodule.
--
-- Handlers are applied in elimination order, peeling layers toward the
-- kernel; changing their order can change semantics:
--
-- @
-- runWorlds (handleNondetFork (handleState s0 prog))
-- @
--
-- Each effect provides a deep definition fold ('reinterpretX'), a
-- no-layer handler ('xHandler'), and any ready-made semantics it needs.
-- Shallow handlers stop at the first suspension; schedulers can then
-- interleave the returned resumptions. Kernel effects ('TurtleF' and
-- 'ForkF') are handled only by the runners in "HLOGO.Compile".
module HLOGO.Effect
  ( module HLOGO.Effect.State
  , module HLOGO.Effect.Nondet
  , module HLOGO.Effect.Random
  , module HLOGO.Effect.Exception
  , module HLOGO.Effect.Exchange
  ) where

import HLOGO.Effect.Exception
import HLOGO.Effect.Exchange
import HLOGO.Effect.Nondet
import HLOGO.Effect.Random
import HLOGO.Effect.State
