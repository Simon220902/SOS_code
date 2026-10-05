module Analysis.State
  ( State(..)
  , Transitions
  , emptyState
  , entryState
  , entryLabel
  , lookup'
  , regValue
  , regOrImmValue
  , setReg
  )
where

import Data.Map (Map, fromList, insert, findWithDefault)

import Ebpf.Asm (Reg(..), RegImm(..))
import Analysis.Bound (constB, sizeB)
import Analysis.Cfg (Label, Trans)
import Analysis.Value

newtype State =
  State
    { regs :: Map Reg Value
    }
  deriving (Eq, Show)

type Transitions = Map Label [(Trans, Label)]

-- | Every register Bottom: the state of an unreachable program point.
-- | Removed memory from the state
emptyState :: State
emptyState = State
  { regs = fromList [(Reg i, Bottom) | i <- [0..10]]
  }

entryState :: State
entryState = State
  { regs = fromList ([(Reg i, top) | i <- [0..10]]
                     ++ [ (Reg 1, Value DB (constB 0) (constB 0))   -- DB
                        , (Reg 2, Value Num sizeB sizeB)            -- SIZE
                        , (Reg 10, Value DB sizeB sizeB)            -- DL
                        ])
  }
  -- (fromList keeps the last value for a key, so r1, r2 and r10 override top)

-- label 0 is always the entry point
entryLabel :: Label
entryLabel = 0

lookup' :: Label -> Map Label State -> State
lookup' = findWithDefault emptyState

regValue :: State -> Reg -> Value
regValue s r = findWithDefault Bottom r (regs s)

regOrImmValue :: State -> RegImm -> Value
regOrImmValue _ (Imm i) = constant (toInteger i)
regOrImmValue s (R r)   = regValue s r

setReg :: Reg -> Value -> State -> State
setReg r v s = s { regs = insert r v (regs s) }
