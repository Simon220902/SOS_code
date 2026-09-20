-- The worklist fixpoint solver: turns a CFG + Ebpf.EvaluateTransition's per-instruction
-- semantics into a converged Map Label State. This module is the public facade for the whole
-- analysis -- it re-exports everything from the submodules it's built from, so existing
-- `import Ebpf.FixpointSolver` call sites don't need to know the implementation is split up.
module Ebpf.FixpointSolver
  ( solve
  , module Ebpf.Lattice
  , module Ebpf.Interval
  , module Ebpf.Compare
  , module Ebpf.BitValues
  , module Ebpf.Shift
  , module Ebpf.IntervalBits
  , module Ebpf.State
  , module Ebpf.EvaluateTransition
  )
where

import Prelude hiding (and, or)
import Data.Map (Map, empty, insert, insertWith, unionWith, findWithDefault, fromList)

import Ebpf.Cfg (CFG, Label, Trans)

import Ebpf.Lattice
import Ebpf.Interval
import Ebpf.Compare
import Ebpf.BitValues
import Ebpf.Shift
import Ebpf.IntervalBits
import Ebpf.State
import Ebpf.EvaluateTransition

generateTransitions :: CFG -> Transitions
generateTransitions cfg =
  foldl (\ transitions (fromLabel, trans, toLabel) ->
    insertWith (++) toLabel [(trans, fromLabel)] transitions
  ) empty cfg

-- for a label, which labels have an edge FROM it -- needed so that when a label's state
-- changes, the labels that *depend on it* (not the label itself) go back on the worklist.
generateSuccessors :: CFG -> Map Label [Label]
generateSuccessors cfg =
  foldl (\ succs (fromLabel, _trans, toLabel) -> insertWith (++) fromLabel [toLabel] succs) empty cfg

initstate :: [Label] -> Map Label State
initstate labels =
  fromList (map (\l -> (l, if l == entryLabel then entryState else emptyState)) labels)

-- widen/narrow, Cousot-style: first iterate to a sound but possibly needlessly wide fixpoint
-- (widening guarantees termination on loops that would otherwise take until Int64's actual
-- bounds to converge), then run a bounded number of narrowing sweeps to claw back precision --
-- narrowing can only shrink bounds that widening had forced to an extreme, so it never
-- compromises soundness, but it also isn't guaranteed to reach its own fixpoint in general,
-- hence the fixed round count rather than iterating narrowing to stability.
solve :: [Label] -> CFG -> Map Label State
solve labels cfg =
  narrow successors labels transitions widened
  where
    transitions = generateTransitions cfg
    successors = generateSuccessors cfg
    widened = solveHelper successors labels transitions empty (initstate labels)

choose :: [Label] -> (Label, [Label])
choose [] = undefined -- shouldn't happen
choose (elm:rest) = (elm, rest)

-- only escalates a label from plain join to widening once it's been revisited more times than
-- there are labels in the program -- an ordinary (non-loop-carried) value converges with full
-- precision in a couple of passes under plain join, and widening every label unconditionally
-- (rather than only the ones repeated revisiting flags as genuinely unbounded) was observed to
-- destroy precision even for values that would have stabilized immediately on their own.
solveHelper :: Map Label [Label] -> [Label] -> Transitions -> Map Label Int -> Map Label State -> Map Label State
solveHelper _ [] _ _ states = states
solveHelper successors labels transitions visits states =
  let (label, labels') = choose labels -- TODO if we don't end up making better choose functions, this should be inlined in this equation's pattern
      oldState = lookup' label states
      fresh = step (findWithDefault [] label transitions) states
      visitCount = findWithDefault 0 label visits + 1
      -- entry has no real predecessors, so it's special-cased to always re-include its ABI seed
      -- rather than collapsing to bottom the moment it's (re)processed.
      newState
        | label == entryLabel        = bigUnion [entryState, fresh]
        | visitCount > length labels = widenState oldState fresh
        | otherwise                   = bigUnion [oldState, fresh]
      visits' = insert label visitCount visits
      states' = insert label newState states
      labels'' = if oldState == newState then labels' else findWithDefault [] label successors ++ labels'
  in solveHelper successors labels'' transitions visits' states'

-- a fixed number of sweeps over every label, each recomputed fresh from (already-widened,
-- progressively tightening) predecessor states and narrowed against its current value.
narrowingRounds :: Int
narrowingRounds = 5

narrow :: Map Label [Label] -> [Label] -> Transitions -> Map Label State -> Map Label State
narrow _ labels transitions states0 = foldl (\states _ -> foldl narrowLabel states labels) states0 [1 .. narrowingRounds]
  where
    narrowLabel states label
      | label == entryLabel = states -- entry's seed is exact, nothing to narrow
      | otherwise =
          let oldState = lookup' label states
              fresh = step (findWithDefault [] label transitions) states
          in insert label (narrowState oldState fresh) states

bigUnion :: [State] -> State
bigUnion = foldl joinState emptyState
  where
    joinState s1 s2 = State
      { regs = unionWith join (regs s1) (regs s2)
      , mem  = unionWith join (mem s1) (mem s2)
      }

-- classic Cousot-style widening for Int64 intervals: if a bound has moved in the "growing"
-- direction since the last iteration, jump straight to the type's extreme rather than continuing
-- to grow incrementally. BitValues has finite height already (only 64 bits, each independently
-- 3-valued) so it doesn't need widening -- plain join there is already guaranteed to stabilize
-- in at most 64 steps.
widenInterval :: Interval64 -> Interval64 -> Interval64
widenInterval Bottom y = y
widenInterval x Bottom = x
widenInterval (Interval lo1 hi1) (Interval lo2 hi2) =
  Interval (if lo2 < lo1 then minBound else lo1) (if hi2 > hi1 then maxBound else hi1)

widenState :: State -> State -> State
widenState old new = State
  { regs = unionWith widenInterval (regs old) (regs new)
  , mem  = unionWith join (mem old) (mem new)
  }

-- narrowing's dual: keep the current bound unless it's sitting at an extreme (a sign that
-- widening put it there artificially, not that it's genuinely unbounded), in which case adopt
-- the fresh recomputation's tighter value. Never grows a bound, so this can only tighten toward
-- (and never past) the true least fixpoint -- soundness is preserved regardless of how many
-- rounds this runs for.
narrowInterval :: Interval64 -> Interval64 -> Interval64
narrowInterval Bottom _ = Bottom
narrowInterval _ Bottom = Bottom
narrowInterval (Interval lo1 hi1) (Interval lo2 hi2) =
  Interval (if lo1 == minBound then lo2 else lo1) (if hi1 == maxBound then hi2 else hi1)

narrowState :: State -> State -> State
narrowState old fresh = State
  { regs = unionWith narrowInterval (regs old) (regs fresh)
  , mem  = mem fresh
  }

-- a predecessor still at its pristine emptyState hasn't been analyzed with any real info yet
-- (as opposed to a label the analysis has *concluded* is genuinely unreachable, which also
-- looks like emptyState, but there's no way to tell those apart at this layer either way) --
-- skipping it here avoids evaluateTransition ever seeing an untouched-register Bottom and
-- spuriously treating it as an arithmetic identity (e.g. subtraction's `Bottom - 1 = -1`),
-- which otherwise injects a fake concrete value from a predecessor that hasn't contributed any
-- real info yet and can stop the fixpoint iteration from converging.
step :: [(Trans, Label)] -> Map Label State -> State
step incoming states =
  bigUnion [ evaluateTransition predState trans
           | (trans, fromLabel) <- incoming
           , let predState = lookup' fromLabel states
           , predState /= emptyState
           ]
