module Ebpf.FixpointSolver
(
  solve
)
where

import Data.Int (Int64, Int8)
import Data.Map (Map, empty, insert, insertWith, fromList, findWithDefault)

import Ebpf.Asm
import Ebpf.Cfg (CFG, Label, Trans)


data Interval a
  = Bottom
  | Interval a a
  deriving (Eq, Show)
type Interval64 = Interval Int64
type Interval8 = Interval Int8
type Transitions = Map Label [(Trans, Label)]

class Lattice a where
  bottom :: a
  top :: a
  join :: a -> a -> a    -- ⊔, merge predecessors
  leq :: a -> a -> Bool -- ⊑, fixpoint termination
  leq x y = join x y == y


instance (Ord a, Bounded a) => Lattice (Interval a) where
  bottom = Bottom
  top = Interval minBound maxBound        -- needs Bounded a

  join Bottom y = y
  join x Bottom = x
  join (Interval lo1 hi1) (Interval lo2 hi2) =
    Interval (min lo1 lo2) (max hi1 hi2)      -- needs Ord a
  -- leq Bottom _ = True
  -- leq _ Bottom = False
  -- leq (Interval lo1 hi1) (Interval lo2 hi2) =
  --   lo2 <= lo1 && hi1 <= hi2                  -- needs Ord a

-- Make Interval a lattice

data State =
  State
    { regs :: Map Reg (Interval64)
    , mem  :: Map Int (Interval8)   -- 0 .. 511
    }
  deriving (Eq, Show)


generateTransitions :: CFG -> Transitions
generateTransitions cfg =
  foldl (\ transitions (fromLabel, trans, toLabel) ->
    insertWith (++) toLabel [(trans, fromLabel)] transitions
  ) empty cfg

emptyState :: State
emptyState = State
  {
    regs = fromList [(Reg i, Bottom) | i <- [0..10]] -- Interval64?
  , mem = fromList [(i, Bottom) | i <- [0..511]] -- Interval8?
  }

lookup' :: Label -> Map Label State -> State
lookup' = findWithDefault emptyState

_initstate :: [Label] -> Map Label State
_initstate labels =
  fromList (map (\l -> (l, emptyState)) labels)

solve :: [Label] -> CFG -> Map Label State
solve labels cfg =
  let states = undefined -- initstate([Label]) :: Map Label State
      transitions = generateTransitions cfg
  in solveHelper labels transitions states

choose :: [Label] -> (Label, [Label])
choose [] = undefined -- shouldn't happen
choose (elm:rest) = (elm, rest)

solveHelper :: [Label] -> Transitions -> Map Label State -> Map Label State
solveHelper [] _ states = states
solveHelper labels transitions states =
  let (label, labels') = choose labels -- TODO if we don't end up making better choose functions, this should be inlined in this equation's pattern
      newState = step (findWithDefault [] label transitions) (lookup' label states)
      states' = insert label newState states -- states joined with newState
      labels'' = if (lookup' label states) == newState then labels' else label : labels' -- TODO and add all dependents
  in solveHelper labels'' transitions states'

bigUnion :: [State] -> State
bigUnion = undefined

step :: [(Trans, Label)] -> State -> State
step transitions state = 
  let evaluations = map (evaluateTransition state) transitions
  in bigUnion evaluations






-- unpackRegImm :: RegImm -> Int64
-- unpackRegImm regimm =
--   case regimm of
--     R reg -> undefined -- bro hvordan unpacker jeg den her type?
--     Imm imm -> imm

evaluateTransition :: State -> (Trans, Label) -> State
evaluateTransition s Unconditional = s
evaluateTransition s (NonCF i) = case i of 
  (Binary bSize binAlu reg regimm) -> undefined
  {-
    We need translator to some kind of bit-represenation for bitwise operations.(Probably use the known-to-be-one-bit-mask and unknow-bit-mask)
    For 32 bit, we need translater to 32 bit intervals...
    For all of these we will just translate back.
    Over/underflow out of scope for this project
    For difficult ones, where it is hard to know anything, we just conclude Top, (leave it for later).
    Most important thing is to always be sound (except for things that are declared out of scope, or just conclude TOP).
    EBPF instruction set for reference: https://docs.kernel.org/bpf/standardization/instruction-set.html?fbclid=IwY2xjawUWOdVwZG9mA2V4dG4DYWVtAjExAHNydGMGYXBwX2lkATAAAR6m4sU0K9_QMRFuUQUFrUBvp493XfLm_apPryUdWNj3eXcUExmLalo3MGFihw_aem_22QlZTsjcQ3QsFpGnJPPtA
  -}
  (Unary bSize unAlu reg) -> undefined
  (Store bSize reg memoryOffset regimm) -> undefined -- memoryOffset is a (Maybe MemoryOffset)
  (Load bSize reg reg memoryOffset) -> undefined  -- memoryOffset is a (Maybe MemoryOffset)
  (LoadImm reg imm) -> undefined
  (LoadMapFd reg imm) -> undefined
  (LoadAbs bSize imm) -> undefined
  (LoadInd bSize reg imm) -> undefined
  (JCond jcmp reg regimm codeOffset) -> undefined
  {-
    Here we need to go from signed 64-bit intervals to unsigned ones:
    to start of with just translate to bit-mask representation, and then translate to unsigned for temp use...
  -}
  (Jmp CodeOffset) -> undefined
  (Call extern) -> undefined
  (Exit) -> undefined
evaluateTransition s (Assert j reg regimm) =
  case j of
    Jeq  -> undefined 
    Jgt  -> undefined
    Jge  -> undefined
    Jlt  -> undefined
    Jle  -> undefined
    Jset -> undefined
    Jne  -> undefined
    Jsgt -> undefined
    Jsge -> undefined
    Jslt -> undefined
    Jsle -> undefined