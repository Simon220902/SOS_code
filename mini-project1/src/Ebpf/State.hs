-- Correctness Observations:
-- - R10 is a frame-pointer pointing to the end of the frame. (and per:
--   https://docs.kernel.org/6.3/bpf/instruction-set.html#id3 it cannot ever be overwritten...)
-- - Wrt. call there is a choice on whether we want to trust the external function to adhere to
--   the eBPF calling-convention (maybe we should make this an option within our analysis)

-- The abstract program state (register + stack-memory contents) and the basic ways to read and
-- write it. Ebpf.EvaluateTransition builds the actual instruction semantics on top of this;
-- Ebpf.FixpointSolver builds the worklist/widen/narrow machinery that drives it to a fixpoint.
module Ebpf.State
  ( State(..)
  , Transitions
  , stackSize
  , emptyState
  , entryState
  , entryLabel
  , lookup'
  , regInterval
  , regOrImmInterval
  , setReg
  , setRegs
  )
where

import Data.Map (Map, fromList, insert, findWithDefault)

import Ebpf.Asm (Reg(..), RegImm(..))
import Ebpf.Cfg (Label, Trans)
import Ebpf.Interval
import Ebpf.BitValues (BitValues(..))

data State =
  State
    { regs :: Map Reg (Interval64)
    , mem  :: Map Int BitValues   -- 0 .. stackSize-1
    -- TODO mem should use 8bit bitmask
    }
  deriving (Eq, Show)

type Transitions = Map Label [(Trans, Label)]

-- the eBPF verifier caps every program at this many bytes of stack (MAX_BPF_STACK in the
-- kernel) by default -- kept as one named, adjustable value rather than matching literals
-- scattered across files, since mem's size, entryState's R10 seed, and
-- Ebpf.EvaluateTransition's bounds check all need to agree on it.
stackSize :: Int
stackSize = 512

emptyState :: State
emptyState = State
  {
    regs = fromList [(Reg i, Bottom) | i <- [0..10]]
  , mem = fromList [(i, BitValues []) | i <- [0 .. stackSize - 1]] -- bottom: not yet written (see readByte)
  }

-- eBPF's calling convention says R1 holds the context pointer and R10 the (read-only) frame
-- pointer at entry; R0/R2-R9 aren't required to be initialized by the verifier's rules, but they
-- concretely hold *some* value at runtime, so Top ("could be anything") is the sound seed for
-- them -- unlike every other label, which correctly starts at Bottom ("not reached yet") and
-- gets refined upward as the fixpoint iteration propagates real info into it. R10 is different
-- from the rest: it's a fixed, known, read-only pointer by definition (not "could be anything"),
-- so it gets a concrete value -- one past the end of the modeled stack region, matching this
-- file's own earlier comment ("R10 is a frame-pointer pointing to the end of the frame"),
-- reached via negative offsets. Seeding it as Top instead (as every other register is) would
-- mean no stack-relative Store/Load could ever resolve to a concrete address.
entryState :: State
entryState = emptyState
  { regs = insert (Reg 10) (Interval stackSize' stackSize') $
      fromList [(Reg i, Interval minBound maxBound) | i <- [0..9]]
  }
  where stackSize' = fromIntegral stackSize

-- label 0 is always the entry point: `label`/`cfg` in Ebpf.Cfg number instructions via `zip [0..]`.
entryLabel :: Label
entryLabel = 0

lookup' :: Label -> Map Label State -> State
lookup' = findWithDefault emptyState

regInterval :: State -> Reg -> Interval64
regInterval s r = findWithDefault Bottom r (regs s)

regOrImmInterval :: State -> RegImm -> Interval64
regOrImmInterval _ (Imm i) = Interval i i
regOrImmInterval s (R r)   = regInterval s r

setReg :: Reg -> Interval64 -> State -> State
setReg r v s = s { regs = insert r v (regs s) }

setRegs :: [(Reg, Interval64)] -> State -> State
setRegs kvs s = foldl (\s' (r, v) -> setReg r v s') s kvs
