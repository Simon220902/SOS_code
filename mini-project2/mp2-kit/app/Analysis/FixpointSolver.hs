module Analysis.FixpointSolver
  ( solve
  )
where

import Data.Map (Map, empty, insert, insertWith, unionWith, findWithDefault, fromList)

import Analysis.Cfg (CFG, Label, Trans)
import Analysis.EvaluateTransition
import Analysis.Lattice
import Analysis.State
import Analysis.Value

generateTransitions :: CFG -> Transitions
generateTransitions = foldl (\ transitions (fromLabel, trans, toLabel) ->
    insertWith (++) toLabel [(trans, fromLabel)] transitions
  ) empty

-- generate map of successors of each state from CFG
generateSuccessors :: CFG -> Map Label [Label]
generateSuccessors = foldl (\ succs (fromLabel, _trans, toLabel) -> insertWith (++) fromLabel [toLabel] succs) empty

initstate :: [Label] -> Map Label State
initstate labels =
  fromList (map (\l -> (l, if l == entryLabel then entryState else emptyState)) labels)

-- chooses the next label from the set
choose :: [Label] -> (Label, [Label])
choose [] = undefined -- shouldn't happen
choose (elm:rest) = (elm, rest)

-- solve by first iterating (bounded number of times),
-- then widening to stabilization,
-- then narrowing (bounded number of times),
-- and finally stabilizing again from the narrowed states
solve :: [Label] -> CFG -> Map Label State
solve labels cfg =
  solveHelper limit successors labels transitions empty narrowed
  where
    limit = length labels
    transitions = generateTransitions cfg
    successors = generateSuccessors cfg
    widened = solveHelper limit successors labels transitions empty (initstate labels)
    narrowed = narrow successors labels transitions widened

-- solveHelper iterates all labels that need it (a bounded number of times, i.e. the number of labels )
-- then it goes on to use widening for labels that have been updated more than that, until stabilized
solveHelper :: Int -> Map Label [Label] -> [Label] -> Transitions -> Map Label Int -> Map Label State -> Map Label State
solveHelper _ _ [] _ _ states = states
solveHelper limit successors labels transitions visits states =
  let (label, labels') = choose labels
      oldState = lookup' label states
      fresh = step (findWithDefault [] label transitions) states
      visitCount = findWithDefault 0 label visits + 1
      -- entry has no real predecessors, so it's special-cased to always re-include its ABI seed
      -- rather than collapsing to bottom the moment it's (re)processed.  Unlike mini-project 1,
      -- the entry is widened like every other label: a backward jump to address 0 makes it a
      -- loop head, and without widening its state could grow for a very long time.
      incoming = if label == entryLabel then bigUnion [entryState, fresh] else fresh
      newState
        | visitCount > limit = widenState oldState incoming
        | otherwise          = bigUnion [oldState, incoming]
      visits' = insert label visitCount visits
      states' = insert label newState states
      labels'' = if oldState == newState then labels' else findWithDefault [] label successors ++ labels'
  in solveHelper limit successors labels'' transitions visits' states'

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
      }

widenValue :: Value -> Value -> Value
widenValue Bottom y = y
widenValue x Bottom = x
widenValue old new
  | new `leq` old = old
  | otherwise     = top

widenState :: State -> State -> State
widenState old new = State
  { regs = unionWith widenValue (regs old) (regs new)
  }

narrowValue :: Value -> Value -> Value
narrowValue Bottom _ = Bottom
narrowValue _ Bottom = Bottom
narrowValue old fresh
  | old == top = fresh
  | otherwise  = old

narrowState :: State -> State -> State
narrowState old fresh = State
  { regs = unionWith narrowValue (regs old) (regs fresh)
  }

-- apply each transition to the state of the label and union the result
step :: [(Trans, Label)] -> Map Label State -> State
step incoming states =
  bigUnion [ evaluateTransition predState trans
           | (trans, fromLabel) <- incoming
           , let predState = lookup' fromLabel states
           , predState /= emptyState
           ]
