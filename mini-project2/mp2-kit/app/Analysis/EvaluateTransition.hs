module Analysis.EvaluateTransition
  ( evaluateTransition
  )
where

import Ebpf.Asm
import Analysis.Cfg (Trans(..))
import Analysis.Compare
import Analysis.State
import Analysis.Value

--  ** Binary ALU ops **

applyBinAlu :: BinAlu -> Value -> Value -> Value
applyBinAlu Add  dst src = addition dst src
applyBinAlu Sub  dst src = subtraction dst src
applyBinAlu Mul  dst src = multiplication dst src
applyBinAlu Div  dst src = division dst src
applyBinAlu Mod  dst src = modulo dst src
applyBinAlu Mov  _   src = src
applyBinAlu Lsh  dst src = lsh dst src
applyBinAlu Rsh  dst src = rsh dst src
applyBinAlu Arsh dst src = arsh dst src
applyBinAlu Or   dst src = bitOr dst src
applyBinAlu And  dst src = bitAnd dst src
applyBinAlu Xor  dst src = bitXor dst src

evalBinary :: BinAlu -> Reg -> RegImm -> State -> State
evalBinary binAlu reg regimm s =
  setReg reg (applyBinAlu binAlu dst src) s
  where
    dst = regValue s reg
    src = regOrImmValue s regimm

-- ** Memory accesses **

-- | Memory is not tracked: the loaded word can be any word.
evalLoad :: Reg -> State -> State
evalLoad dstReg s = setReg dstReg top s

-- ** Jump-comparison narrowing **

applyJcmp :: Jcmp -> Value -> Value -> (Value, Value)
applyJcmp Jeq  = jeq
applyJcmp Jne  = jne
applyJcmp Jgt  = jgt
applyJcmp Jge  = jge
applyJcmp Jlt  = jlt
applyJcmp Jle  = jle
applyJcmp Jsgt = jsgt
applyJcmp Jsge = jsge
applyJcmp Jslt = jslt
applyJcmp Jsle = jsle
applyJcmp Jset = jset

-- ** Top-level dispatch **

evaluateTransition :: State -> Trans -> State
evaluateTransition s Unconditional = s
evaluateTransition s (NonCF instr) = case instr of
  Binary _ binAlu reg regimm       -> evalBinary binAlu reg regimm s
  Load _ dstReg _ _                -> evalLoad dstReg s
  -- a store changes no register
  Store {}                         -> s
  -- not part of micro-eBPF (the input is well-formed), or never on a
  -- NonCF edge given how Analysis.Cfg builds the CFG
  _                                -> s
evaluateTransition s (Assert jcmp reg regimm) =
  let dst = regValue s reg
      src = regOrImmValue s regimm
      (narrowedDst, narrowedSrc) = applyJcmp jcmp dst src
  in if narrowedDst == Bottom || narrowedSrc == Bottom -- if a conditional operator gives bottom it is known to be dead and we reflect this with the empty state
     then emptyState
     else case regimm of
       Imm _  -> setReg reg narrowedDst s
       R src' -> setReg src' narrowedSrc (setReg reg narrowedDst s)
