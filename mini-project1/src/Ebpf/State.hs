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
    , mem  :: Map Int BitValues -- BitValues should be 8-bits long or [] (i.e. Bot)
    }
  deriving (Eq, Show)

type Transitions = Map Label [(Trans, Label)]

stackSize :: Int
stackSize = 512

emptyState :: State
emptyState = State
  {
    regs = fromList [(Reg i, Bottom) | i <- [0..10]]
  , mem = fromList [(i, BitValues []) | i <- [0 .. stackSize - 1]] -- bottom: not yet written (see readByte)
  }

entryState :: State
entryState = emptyState
  { regs = insert (Reg 10) (Interval stackSize' stackSize') $ -- R10 is hardcoded to be the framepointer, as an approximation we hardcode it to be stacksize
      fromList [(Reg i, Interval minBound maxBound) | i <- [0..9]]
  }
  where stackSize' = fromIntegral stackSize

-- label 0 is always the entry point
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