module Ebpf.FixpointSolver
  ( solve
  , bigUnion
  , module Ebpf.Lattice
  , module Ebpf.SecurityLevel
  , module Ebpf.State
  , module Ebpf.EvaluateTransition
  )
where

import Prelude hiding (and, or)
import Data.Map (Map, empty, insert, insertWith, unionWith, findWithDefault, fromList)
import Data.Set (Set)
import qualified Data.Set as Set

import Ebpf.Cfg (CFG, Label, Trans)

import Ebpf.Lattice
import Ebpf.SecurityLevel
import Ebpf.PostDominanceFrontier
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

initstate :: State -> [Label] -> Map Label State
initstate entryState labels =
  fromList (map (\l -> (l, if l == entryLabel then entryState else emptyState)) labels)

-- chooses the next label from the set
choose :: [Label] -> (Label, [Label])
choose [] = undefined -- shouldn't happen
choose (elm:rest) = (elm, rest)

-- solve by first iterating (bounded number of times),
-- then widening to stabilization
-- and finally narrowing (bounded number of times)
solve :: State -> [Label] -> CFG -> Map Label State
solve entryState labels cfg =
  solveHelper cd entryState successors labels transitions pcAt (initstate entryState labels)
  where
    transitions = generateTransitions cfg
    successors = generateSuccessors cfg
    cd = calculateCD cfg
    pcAt = pc cfg cd

-- solveHelper iterates all labels that need it (a bounded number of times, i.e. the number of labels )
-- then it goes on to use widening for labels that have been updated more than that, until stabilized
solveHelper :: Map Label (Set Label) -> State -> Map Label [Label] -> [Label] -> Transitions -> (Map Label State -> Label -> SecurityLevel) -> Map Label State -> Map Label State
solveHelper _ _ _ [] _ _ states = states
solveHelper cd entryState successors labels transitions pcAt states =
  let (label, labels') = choose labels
      oldState = lookup' label states
      fresh = step pcAt (findWithDefault [] label transitions) states
      -- entry has no real predecessors, so it's special-cased to always re-include its ABI seed
      -- rather than collapsing to bottom the moment it's (re)processed.
      incoming = if label == entryLabel then bigUnion [entryState, fresh] else fresh
      newState = bigUnion [oldState, incoming]
      states' = insert label newState states
      -- if label is a branch, the pc of every label it controls reads its state,
      -- and that pc is used on the edges out of those labels
      pcAffected = concatMap (\n -> findWithDefault [] n successors) (Set.toList (findWithDefault Set.empty label cd))
      labels'' = if oldState == newState then labels' else findWithDefault [] label successors ++ labels' ++ pcAffected
  in solveHelper cd entryState successors labels'' transitions pcAt states'

bigUnion :: [State] -> State
bigUnion = foldl joinState emptyState
  where
    joinState s1 s2 = State
      { regs = unionWith join (regs s1) (regs s2)
      , mem  = unionWith join (mem s1) (mem s2)
      }

-- apply each transition to the state of the label and union the result
-- pcAt gives the pc of a label given the current states
step :: (Map Label State -> Label -> SecurityLevel) -> [(Trans, Label)] -> Map Label State -> State
step pcAt incoming states =
  bigUnion [ evaluateTransition (pcAt states fromLabel) predState trans
           | (trans, fromLabel) <- incoming
           , let predState = lookup' fromLabel states
           ]
