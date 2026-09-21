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
import Ebpf.Interval
import Ebpf.BitValues
import Ebpf.Compare
import Ebpf.Shift
import Ebpf.IntervalBits
import Ebpf.State

--  ** Binary ALU ops **

-- Or/And/Xor go through the bit domain 
bitwiseViaBitValues :: (BitValues -> BitValues -> BitValues) -> Interval64 -> Interval64 -> Interval64
bitwiseViaBitValues _  Bottom _ = Bottom
bitwiseViaBitValues _  _ Bottom = Bottom
bitwiseViaBitValues op dst src =
  maybe (Interval minBound maxBound) id $
    bitValuesToInterval64 $ op (interval64ToBitValues dst) (interval64ToBitValues src)

applyBinAlu :: BSize -> BinAlu -> Interval64 -> Interval64 -> Interval64
applyBinAlu _     Add  dst src = addition dst src
applyBinAlu _     Sub  dst src = subtraction dst src
applyBinAlu _     Mul  dst src = multiplication dst src
applyBinAlu _     Div  dst src = division dst src
applyBinAlu _     Mod  dst src = modulo dst src
applyBinAlu _     Mov  _   src = src
applyBinAlu bsize Lsh  dst src = lsh bsize dst src
applyBinAlu bsize Rsh  dst src = rsh bsize dst src
applyBinAlu bsize Arsh dst src = arsh bsize dst src
applyBinAlu _     Or   dst src = bitwiseViaBitValues or  dst src
applyBinAlu _     And  dst src = bitwiseViaBitValues and dst src
applyBinAlu _     Xor  dst src = bitwiseViaBitValues xor dst src

evalBinary :: BSize -> BinAlu -> Reg -> RegImm -> State -> State
evalBinary bsize binAlu reg regimm s =
  setReg reg (trunc (applyBinAlu bsize binAlu (trunc dst) (trunc src))) s
  where
    dst = regInterval s reg
    src = regOrImmInterval s regimm
    trunc = if bsize == B32 then truncateToU32 else id

-- ** Unary ALU ops **
applyUnAlu :: BSize -> UnAlu -> Interval64 -> Interval64
applyUnAlu bsize Neg v = trunc (neg (trunc v))
  where trunc = if bsize == B32 then truncateToU32 else id
applyUnAlu bsize _ _ = undefined

evalUnary :: BSize -> UnAlu -> Reg -> State -> State
evalUnary bsize unAlu reg s = setReg reg (applyUnAlu bsize unAlu (regInterval s reg)) s

-- ** Memory model **
byteWidthOf :: BSize -> Int
byteWidthOf B8  = 1
byteWidthOf B16 = 2
byteWidthOf B32 = 4
byteWidthOf B64 = 8

topByte :: BitValues
topByte = BitValues (replicate 8 (False, True))

readByte :: State -> Int -> BitValues
readByte s a = case findWithDefault (BitValues []) a (mem s) of
  BitValues [] -> topByte
  b            -> b

resolveAddr :: State -> Reg -> Maybe MemoryOffset -> Interval64
resolveAddr s baseReg moffset =
  addition (regInterval s baseReg) (maybe (Interval 0 0) (\o -> Interval o o) moffset)


-- splits a k byte MSB-first bit list into `width` 8-bit chunks in little-endian
toBytesLE :: Int -> [(Bool, Bool)] -> [BitValues]
toBytesLE width bits64 = reverse [BitValues (chunkAt i) | i <- [0 .. width - 1]]
  where
    lowBits = drop (64 - 8 * width) bits64
    chunkAt i = take 8 (drop (8 * i) lowBits)

-- reassembles little-endian bytes back into a 64-bit MSB-first BitValues (zero-extending upper bits)
fromBytesLE :: [BitValues] -> BitValues
fromBytesLE addrAscendingBytes =
  BitValues (replicate (64 - 8 * length addrAscendingBytes) (False, False) ++ msbFirstBits)
  where msbFirstBits = concatMap (\(BitValues b) -> b) (reverse addrAscendingBytes)

possibleStartAddrs :: BSize -> Interval64 -> Maybe [Int]
possibleStartAddrs _ Bottom = Nothing
possibleStartAddrs bsize (Interval lo hi)
  | lo < 0                                      = Nothing
  | fromIntegral hi + width - 1 > stackSize - 1 = Nothing
  | otherwise                                    = Just [fromIntegral lo .. fromIntegral hi]
  where width = byteWidthOf bsize

bytesOfInterval :: BSize -> Interval64 -> [BitValues]
bytesOfInterval bsize v = toBytesLE (byteWidthOf bsize) bits64
  where
    BitValues raw = interval64ToBitValues v
    bits64 = if length raw == 64 then raw else replicate 64 (False, True) -- Top fallback

evalStore :: BSize -> Reg -> Maybe MemoryOffset -> RegImm -> State -> State
evalStore bsize baseReg moffset src s =
  case possibleStartAddrs bsize addr of
    Nothing    -> s { mem = fmap (`join` topByte) (mem s) } -- Trash memory
    Just addrs -> s { mem = foldl (\m c -> insert c (afterStore addrs c) m) (mem s) (reachableCells addrs) }
  where
    addr = resolveAddr s baseReg moffset
    width = byteWidthOf bsize
    storedBytes = bytesOfInterval bsize (regOrImmInterval s src)

    spanOf a = [a .. a + width - 1]
    reachableCells addrs = nub (concatMap spanOf addrs)
    touchingAddrs addrs c = [a | a <- addrs, c `elem` spanOf a]
    
    afterStore addrs c = foldr1 join (writtenCandidates ++ unchangedCandidate)
      where
        touching = touchingAddrs addrs c
        writtenCandidates = [storedBytes !! (c - a) | a <- touching]
        unchangedCandidate = if length touching == length addrs then [] else [readByte s c]

evalLoad :: BSize -> Reg -> Reg -> Maybe MemoryOffset -> State -> State
evalLoad bsize dstReg baseReg moffset s =
  case possibleStartAddrs bsize addr of
    Nothing    -> setReg dstReg (Interval minBound maxBound) s
    Just addrs -> setReg dstReg (foldr1 join (map loadAt addrs)) s
  where
    addr = resolveAddr s baseReg moffset
    loadAt a = maybe (Interval minBound maxBound) id $
      bitValuesToInterval64 $ fromBytesLE $ map (readByte s) [a .. a + byteWidthOf bsize - 1]

-- ** Jump-comparison narrowing **

applyJcmp :: Jcmp -> Interval64 -> Interval64 -> (Interval64, Interval64)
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

-- ** Top-level dispatch **

evaluateTransition :: State -> Trans -> State
evaluateTransition s Unconditional = s
evaluateTransition s (NonCF instr) = case instr of
  Binary bsize binAlu reg regimm    -> evalBinary bsize binAlu reg regimm s
  Unary bsize unAlu reg             -> evalUnary bsize unAlu reg s
  Store bsize baseReg moffset src   -> evalStore bsize baseReg moffset src s
  Load bsize dstReg baseReg moffset -> evalLoad bsize dstReg baseReg moffset s
  LoadImm reg imm                   -> setReg reg (Interval imm imm) s
  LoadMapFd reg _                   -> setReg reg (Interval minBound maxBound) s
  LoadAbs _ _                       -> setReg r0 (Interval minBound maxBound) s
  LoadInd _ _ _                     -> setReg r0 (Interval minBound maxBound) s
  -- R0 gets the (unknown) return value; R1-R5 are caller-saved/clobbered by convention
  Call _                            -> setRegs [(Reg i, Interval minBound maxBound) | i <- [0 .. 5]] s
  -- unreachable given how Ebpf.Cfg builds the CFG.
  Jmp _                             -> s
  JCond {}                          -> s
  Exit                              -> s
evaluateTransition s (Assert jcmp reg regimm) =
  let dst = regInterval s reg
      src = regOrImmInterval s regimm
      (narrowedDst, narrowedSrc) = applyJcmp jcmp dst src
  in if narrowedDst == Bottom || narrowedSrc == Bottom -- if a conditional operator gives bottom it is known to be dead and we reflect this with the empty state
     then emptyState
     else case regimm of
       Imm _  -> setReg reg narrowedDst s
       R src' -> setReg src' narrowedSrc (setReg reg narrowedDst s)
