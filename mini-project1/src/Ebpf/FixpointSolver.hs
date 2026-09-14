module Ebpf.FixpointSolver
(

)
where

import Ebpf.Cfg (CFG, Label)

newtype Interval a = Bottom | Interval a a
type Interval64 = Interval Int64
type Interval8 = Interval Int8
type Transitions = Map Label [(Trans, Label)]

-- Make Interval a lattice

data State = State
  { regs :: Map Reg (Interval64)
  , mem  :: Map Int (Interval8)   -- 0 .. 511
  } deriving (Eq, Show)

GenerateTransitions :: CFG -> Transitions
GenerateTransitions cfg =
  foldl (\transitions (fromLabel, trans, toLabel) ->
    map.insertWith (++) toLabel [(trans, fromLabel)] transitions
  ) cfg Map.empty

emptyState :: State
emptyState = 
  {
    regs = Map.fromList [(Reg i, Bottom) | i in [0..10]] -- Interval64?
    mem = Map.fromList [(i, Bottom) | i in [0..511]] -- Interval8?
  }

initstate :: [Label] -> Map Label State
initstate labels =
  Map.fromList(map (\l -> emptyState) labels)

solve :: [Label] -> CFG -> Map Label State
solve labels cfg =
  let states = initstate([Label]) :: Map Label State
  let transitions = GenerateTransitions cfg
  solveHelper labels transitions states

choose :: [Label] -> (Label, [Label])
choose [] = undefined -- shouldn't happen
choose (elm:rest) = (elm, rest)

solveHelper :: [Label] -> Transitions -> Map Label State -> Map Label State
solveHelper [] _ states = states
solveHelper labels transitions states =
  let (l, labels') = choose labels 
  let newState = step transitions[label] label state[label]
  let states' = states joined with newState
  labels' = case state[label] of
    newState -> labels'
    _ -> label : labels'
  solveHelper labels' transitions states'

bigUnion :: [State] -> State
bigUnion = undefined

step :: [(Trans, Label)] -> State -> State
step transitions states = 
  let evaluations = map (evaluateTransition state) transitions
  newState = foldl bigUnion evaluations

evaluateTransition :: State -> (Trans, Label) -> State
evaluateTransition state transitions = undefined