module Ebpf.EvaluateTransition
  ( evaluateTransition
  )
where

import Prelude hiding (and, or)
import Data.List (nub)
import Data.Map (insert, findWithDefault)

import Ebpf.Asm
import Ebpf.Cfg (Trans(..), r0)
import Ebpf.Lattice (join)
import Ebpf.SecurityLevel
import Ebpf.State

--  a op b
--              pc,                        Gamma(a),        Gamma(b),        Gamma'(a) (I.e. a's new security level)
applyBinAlu ::  SecurityLevel -> BinAlu -> SecurityLevel -> SecurityLevel -> SecurityLevel
applyBinAlu pc Mov _ b = join pc b
applyBinAlu pc _   a b = join pc (join a b)

evalBinary :: SecurityLevel -> BSize -> BinAlu -> Reg -> RegImm -> State -> State
evalBinary pc _ binAlu reg regimm s =
  setReg reg (applyBinAlu pc binAlu dst src) s
  where
    dst = regLevel s reg
    src = regOrImmLevel s regimm

evalUnary :: SecurityLevel -> BSize -> UnAlu -> Reg -> State -> State
evalUnary pc _ _ reg s = setReg reg (join pc dst) s
  where
  dst = regLevel s reg

byteWidthOf :: BSize -> Int
byteWidthOf B8  = 1
byteWidthOf B16 = 2
byteWidthOf B32 = 4
byteWidthOf B64 = 8

withinMemBounds :: BSize -> MemoryOffset -> Bool
withinMemBounds bsize offset =
  -stackSize <= fromIntegral offset && offset < -(fromIntegral (byteWidthOf bsize) - 1)

evalStore :: SecurityLevel -> BSize -> Reg -> Maybe MemoryOffset -> RegImm -> State -> State
evalStore pc bsize (Reg 10) (Just offset) src s | withinMemBounds bsize offset =
  -- Here if it is a proper address (wrt. bsize), then it simply writes the join of pc and srcRegImm to those affected "bytes"
  foldl (\ s i -> s {mem = insert (stackSize + fromIntegral offset + i) level (mem s)}) s [0..(byteWidthOf bsize)-1]
  -- setReg r v s = s { regs = insert r v (regs s) }
  where
    level = join pc (regOrImmLevel s src)
evalStore pc _ baseReg _ src s =
  -- Here we want if either pc, dst or src is secret then the whole memory becomes secret.
  case join pc (join (regLevel s baseReg) (regOrImmLevel s src)) of
    High -> s {mem = mem highState} -- if the update in anyway was secret all of memory becomes secret
    Low -> s -- This would not have changed things for the worse

evalLoad :: SecurityLevel -> BSize -> Reg -> Reg -> Maybe MemoryOffset -> State -> State
evalLoad pc bsize dstReg baseReg moffset s =
  setReg dstReg level s
  where
    memLevel =
      foldl (\ acc i -> join acc $ findWithDefault Low i (mem s)) Low $
        (case (baseReg, moffset) of
          ((Reg 10), (Just offset)) | withinMemBounds bsize offset ->
            -- If it is reg 10 we know something specific about it...
            [stackSize + fromIntegral offset .. stackSize + fromIntegral offset + (byteWidthOf bsize) - 1]
          _ ->
            -- Otherwise the question just is whether there is any secret in memory..
            [0..stackSize-1])
    level = join pc (join (regLevel s baseReg) memLevel)

evaluateTransition :: SecurityLevel -> State -> Trans -> State
evaluateTransition pc s Unconditional = s
evaluateTransition pc s (NonCF instr) = case instr of
  Binary bsize binAlu reg regimm    -> evalBinary pc bsize binAlu reg regimm s
  Unary bsize unAlu reg             -> evalUnary pc bsize unAlu reg s

  Store bsize baseReg moffset src   -> evalStore pc bsize baseReg moffset src s
  Load bsize dstReg baseReg moffset -> evalLoad pc bsize dstReg baseReg moffset s
  
  LoadImm reg imm                   -> undefined
  LoadMapFd reg _                   -> undefined
  LoadAbs _ _                       -> undefined
  LoadInd _ _ _                     -> undefined
  Call _                            -> undefined
  -- unreachable given how Ebpf.Cfg builds the CFG.
  Jmp _                             -> undefined
  JCond {}                          -> undefined
  Exit                              -> undefined
evaluateTransition pc s (Assert jcmp reg regimm) = s -- for now I think this will be handled in pc?