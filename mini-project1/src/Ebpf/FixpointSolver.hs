module Ebpf.FixpointSolver
(

)
where

newtype Interval a = Bottom | Interval a a
type Interval64 = Interval Int64
type Interval8 = Interval Int8

-- Make Interval a lattice

data State = State
  { regs :: Map Reg (Interval64)
  , mem  :: Map Int (Interval8)   -- 0 .. 511
  } deriving (Eq, Show)



initstate :: State

solve :: FlowEquation -> State -> State
step :: FlowEquation -> State -> State

solve :: Set FlowEquation -> State
    --state = initstate

step :: Map Label (FlowEquation, State) -> Map FlowEquation State
    

step :: Label -> invCFG -> State -> State
    transitions = -- slå op i invCFG


evaluateTransition :: ?? -> State
    


data Update
  = 

-----

data FlowEquation
  = Arithmetic Reg op RegImm      -- arithmetics and assignemnt
  | Load Reg RegImm               -- load
  | Store Reg RegImm              -- store
  | Flow Label
  | Lub FlowEquation FlowEquation -- join



