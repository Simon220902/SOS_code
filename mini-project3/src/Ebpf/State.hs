module Ebpf.State
  ( State(..)
  , Transitions
  , stackSize
  , emptyState
  , highState
  , entryLabel
  , lookup'
  , regLevel
  , regOrImmLevel
  , setReg
  , setRegs
  )
where

import Data.Map (Map, fromList, insert, findWithDefault)

import Ebpf.Asm (Reg(..), RegImm(..))
import Ebpf.Cfg (Label, Trans)
import Ebpf.SecurityLevel

data State =
  State
    { regs :: Map Reg SecurityLevel
    , mem  :: Map Int SecurityLevel
    }
  deriving (Eq, Show)

type Transitions = Map Label [(Trans, Label)]

stackSize :: Int
stackSize = 512

emptyState :: State
emptyState = State
  {
    regs = fromList [(Reg i, Low) | i <- [0..10]]
  , mem = fromList [(i, Low) | i <- [0 .. stackSize - 1]]
  }

highState :: State
highState = State
  {
    regs = fromList [(Reg i, High) | i <- [0..10]]
  , mem = fromList [(i, High) | i <- [0 .. stackSize - 1]]
  }

-- label 0 is always the entry point
entryLabel :: Label
entryLabel = 0

lookup' :: Label -> Map Label State -> State
lookup' = findWithDefault emptyState

regLevel :: State -> Reg -> SecurityLevel
regLevel s r = findWithDefault Low r (regs s)

regOrImmLevel :: State -> RegImm -> SecurityLevel
regOrImmLevel _ (Imm _) = Low -- We assume all immediates are low security
regOrImmLevel s (R r)   = regLevel s r

setReg :: Reg -> SecurityLevel -> State -> State
setReg r v s = s { regs = insert r v (regs s) }

setRegs :: [(Reg, SecurityLevel)] -> State -> State
setRegs kvs s = foldl (\s' (r, v) -> setReg r v s') s kvs