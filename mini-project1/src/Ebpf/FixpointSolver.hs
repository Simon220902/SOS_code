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

-- generate map of successors of each state from CFG
generateSuccessors :: CFG -> Map Label [Label]
generateSuccessors cfg =
  foldl (\ succs (fromLabel, _trans, toLabel) -> insertWith (++) fromLabel [toLabel] succs) empty cfg

initstate :: [Label] -> Map Label State
initstate labels =
  fromList (map (\l -> (l, if l == entryLabel then entryState else emptyState)) labels)

-- chooses the next label from the set
choose :: [Label] -> (Label, [Label])
choose [] = undefined -- shouldn't happen
choose (elm:rest) = (elm, rest)

-- solve by first iterating (bounded number of times),
-- then widening to stabilization
-- and finally narrowing (bounded number of times)
solve :: [Label] -> CFG -> Map Label State
solve labels cfg =
  narrow successors labels transitions widened
  where
    transitions = generateTransitions cfg
    successors = generateSuccessors cfg
    widened = solveHelper successors labels transitions empty (initstate labels)

-- solveHelper iterates all labels that need it (a bounded number of times, i.e. the number of labels )
-- then it goes on to use widening for labels that have been updated more than that, until stabilized
solveHelper :: Map Label [Label] -> [Label] -> Transitions -> Map Label Int -> Map Label State -> Map Label State
solveHelper _ [] _ _ states = states
solveHelper successors labels transitions visits states =
  let (label, labels') = choose labels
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

-- apply each transition to the state of the label and union the result
step :: [(Trans, Label)] -> Map Label State -> State
step incoming states =
  bigUnion [ evaluateTransition predState trans
           | (trans, fromLabel) <- incoming
           , let predState = lookup' fromLabel states
           , predState /= emptyState
           ]
