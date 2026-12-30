-----------------------------------------------------------------------------
-- |
-- Module      :  AFSM
-- Copyright   :  (c) Hanzhong Xu, Meng Meng 2016-2026
-- License     :  MIT License
--
-- Maintainer  :  hanzh.xu@gmail.com
-- Stability   :  experimental
-- Portability :  non-portable (GHC extensions)
--
-- Modernized umbrella API for AFSM v0.2 (/Arrowized Functional State Machines/):
--
-- * "AFSM.Para": Closure-free parameterized monadic Mealy machines ('PSM')
--   forming a @Para@ bicategory with explicit-state mode switching ('modePSM',
--   'switchPSM', 'dSwitchPSM', 'rSwitchPSM') and optional 'TimedPSM'.
-- * "AFSM.Para.Arrow" (opt-in, not re-exported here to avoid clashing with
--   "Control.Arrow"): Standard 3-character arrow operators ('>>>', '<<<',
--   '***', '&&&', '+++', '|||', '^>>', '>>^') overloaded for explicit-state
--   'PSM' and legacy 'Control.AFSM.CoreType.SM' machines via 'ParaCategory',
--   'ParaArrow', 'ParaArrowChoice', and 'ParaArrowLoop'.
-- * "AFSM.Snapshot": Direct JSON/Binary state serialization, fast existential
--   'SomePSM' arrows, whole-network JSON-serializable 'SnapPSM' @proc@ arrows,
--   and 'TimeTravel' counterfactual branch replay.
-- * "AFSM.Circuit": Typed GADT circuit reification ('Circuit', 'SnapCircuit'),
--   compilation, metrics, and Mermaid / Graphviz DOT / ASCII rendering.
-- * "AFSM.Concurrent": Backpressured 'BoundedChan', multi-rate 'LatestVar',
--   burst-folding 'AccumChan', and structured 'StageHandle' pipelines.
-- * "AFSM.Compat": Zero-friction bidirectional bridges with 2016 @Control.AFSM@
--   and @Data.AFSM@.
-----------------------------------------------------------------------------

module AFSM
  ( module AFSM.Para
  , module AFSM.Snapshot
  , module AFSM.Circuit
  , module AFSM.Concurrent
  , module AFSM.Compat
  ) where

import AFSM.Circuit
import AFSM.Compat
import AFSM.Concurrent
import AFSM.Para
import AFSM.Snapshot
