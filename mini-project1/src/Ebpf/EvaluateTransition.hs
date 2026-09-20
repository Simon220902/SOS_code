-- The actual eBPF instruction semantics: given a program State and a CFG transition, compute the
-- resulting State. This is where every other module comes together -- Ebpf.State for reading and
-- writing registers/memory, Ebpf.Interval/Ebpf.Compare/Ebpf.Shift/Ebpf.BitValues/
-- Ebpf.IntervalBits for the actual per-instruction abstract operations.
--
-- Over/underflow is out of scope for this project (see Ebpf.Interval's addition/multiplication
-- and Ebpf.Shift's lsh comments). LoadMapFd/LoadAbs/LoadInd/Call all touch state this analysis
-- has no model for at all (map file descriptors, packet data, arbitrary helper-function calling
-- conventions) -- matching this file's stated approach ("for difficult ones... just conclude
-- Top... most important thing is to always be sound"), these soundly Top out whatever they touch
-- rather than attempt real semantics for state that isn't modeled.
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

-- Binary ALU ops ----------------------------------------------------------------------------

-- Or/And/Xor go through the bit domain (see the earlier lsh/rsh/arsh discussion for why shifts
-- don't need to, but genuinely bitwise ops do). A Bottom operand short-circuits to Bottom,
-- matching every other binop in this file; a failed round-trip (e.g. an operand interval that
-- straddles zero, which interval64ToBitValues can't represent precisely) falls back to Top, the
-- sound direction, same as le/be.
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

-- "dst = (u32) dst OP (u32) src" for BPF_ALU: truncating both operands (not just the result) to
-- u32 first matters for Div/Mod specifically, since modular reduction doesn't distribute over
-- division (unlike Add/Sub/Mul/the bitwise ops, where truncating just the result would give the
-- same answer) -- truncating everything uniformly is simplest and correct for all of them.
evalBinary :: BSize -> BinAlu -> Reg -> RegImm -> State -> State
evalBinary bsize binAlu reg regimm s =
  setReg reg (trunc (applyBinAlu bsize binAlu (trunc dst) (trunc src))) s
  where
    dst = regInterval s reg
    src = regOrImmInterval s regimm
    trunc = if bsize == B32 then truncateToU32 else id

-- Unary ALU ops -------------------------------------------------------------------------------

-- Neg is arithmetic negation, not bitwise complement -- the ISA doc's own pseudocode
-- ("dst = ~src") is misleading here; the real kernel interpreter (kernel/bpf/core.c) has
-- `ALU_NEG: DST = (u32) -DST;` / `ALU64_NEG: DST = -DST;`, i.e. arithmetic negate, matching neg.
applyUnAlu :: BSize -> UnAlu -> Interval64 -> Interval64
applyUnAlu bsize Neg v = trunc (neg (trunc v))
  where trunc = if bsize == B32 then truncateToU32 else id
applyUnAlu bsize Le  v = le bsize v
applyUnAlu bsize Be  v = be bsize v

evalUnary :: BSize -> UnAlu -> Reg -> State -> State
evalUnary bsize unAlu reg s = setReg reg (applyUnAlu bsize unAlu (regInterval s reg)) s

-- Memory model ----------------------------------------------------------------------------------
--
-- mem tracks one BitValues per byte over a fixed 512-byte region (the stack; addresses outside
-- it, or reached via pointers this analysis has no model for -- packet data, map memory -- are
-- out of scope, see the Call/LoadAbs/LoadInd/LoadMapFd handling below). The ISA doesn't pin down
-- the byte order for multi-byte loads/stores (only for the *encoding* of imm/offset fields, not
-- for data read/written at runtime), so this picks an explicit, documented convention:
-- little-endian (lowest address holds the least-significant byte), matching the overwhelmingly
-- common target.

byteWidthOf :: BSize -> Int
byteWidthOf B8  = 1
byteWidthOf B16 = 2
byteWidthOf B32 = 4
byteWidthOf B64 = 8

topByte :: BitValues
topByte = BitValues (replicate 8 (False, True))

-- a byte that's still at lattice-bottom (never written) is read as Top, not Bottom: we don't do
-- def-before-use tracking, and a byte concretely does hold *some* value at runtime even if this
-- analysis hasn't seen a write to it on this path yet.
readByte :: State -> Int -> BitValues
readByte s a = case findWithDefault (BitValues []) a (mem s) of
  BitValues [] -> topByte
  b            -> b

resolveAddr :: State -> Reg -> Maybe MemoryOffset -> Interval64
resolveAddr s baseReg moffset =
  addition (regInterval s baseReg) (maybe (Interval 0 0) (\o -> Interval o o) moffset)

-- every possible starting address the (possibly-ranged) address interval could concretely be,
-- each one's whole [addr, addr+width-1] span validated to stay within the modeled stackSize-byte
-- region. Bounded by construction: the modeled region only has stackSize addresses, so this can
-- never enumerate more than that regardless of how wide the address interval is. Nothing means
-- some possible address reaches outside the modeled region (or the interval is Bottom), which
-- this analysis has no way to soundly account for.
possibleStartAddrs :: BSize -> Interval64 -> Maybe [Int]
possibleStartAddrs _ Bottom = Nothing
possibleStartAddrs bsize (Interval lo hi)
  | lo < 0                                      = Nothing
  | fromIntegral hi + width - 1 > stackSize - 1 = Nothing
  | otherwise                                    = Just [fromIntegral lo .. fromIntegral hi]
  where width = byteWidthOf bsize

-- splits a 64-bit MSB-first bit list into `width` 8-bit chunks, keeping only the low width*8
-- bits (matching how a Store truncates to the requested width), in address-ascending
-- (little-endian) order.
toBytesLE :: Int -> [(Bool, Bool)] -> [BitValues]
toBytesLE width bits64 = reverse [BitValues (chunkAt i) | i <- [0 .. width - 1]]
  where
    lowBits = drop (64 - 8 * width) bits64
    chunkAt i = take 8 (drop (8 * i) lowBits)

-- reassembles address-ascending (little-endian) bytes back into a 64-bit MSB-first BitValues,
-- zero-extending the upper bits -- BPF_LDX loads are always zero-extending (the ISA's
-- "(u32 *)"/"(u16 *)" casts on the load pseudocode), there's no sign-extending load.
fromBytesLE :: [BitValues] -> BitValues
fromBytesLE addrAscendingBytes =
  BitValues (replicate (64 - 8 * length addrAscendingBytes) (False, False) ++ msbFirstBits)
  where msbFirstBits = concatMap (\(BitValues b) -> b) (reverse addrAscendingBytes)

bytesOfInterval :: BSize -> Interval64 -> [BitValues]
bytesOfInterval bsize v = toBytesLE (byteWidthOf bsize) bits64
  where
    BitValues raw = interval64ToBitValues v
    bits64 = if length raw == 64 then raw else replicate 64 (False, True) -- Top fallback

-- with several possible addresses, only the cells at least one candidate could reach are
-- touched at all -- everywhere else is left completely alone, not blanket-Top'd. For each
-- reachable cell, the sound value is the join of: the specific byte the store would write there
-- for every candidate address whose span includes it, plus (unless *every* candidate address's
-- span includes it, i.e. it's guaranteed to be overwritten no matter which address is the real
-- one) the cell's current value, since the store might not have touched it at all. This
-- subsumes the old single-address case exactly: with one candidate, every reachable cell is
-- trivially "touched by all of them", so the join degenerates to just the written byte.
evalStore :: BSize -> Reg -> Maybe MemoryOffset -> RegImm -> State -> State
evalStore bsize baseReg moffset src s =
  case possibleStartAddrs bsize addr of
    -- address not pinned down at all: the write could have landed anywhere in the modeled
    -- region, so every cell must soundly account for "might now be this write's (unknown) value"
    Nothing    -> s { mem = fmap (`join` topByte) (mem s) }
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

-- when the address is pinned to a single point, this reduces to loading exactly that span; when
-- it's a range of possible (but still fully in-bounds) addresses, it loads the value at each
-- possible address and joins them all together -- much more precise than falling back to Top
-- for any non-singleton range, since it only unions the values actually reachable.
evalLoad :: BSize -> Reg -> Reg -> Maybe MemoryOffset -> State -> State
evalLoad bsize dstReg baseReg moffset s =
  case possibleStartAddrs bsize addr of
    Nothing    -> setReg dstReg (Interval minBound maxBound) s
    Just addrs -> setReg dstReg (foldr1 join (map loadAt addrs)) s
  where
    addr = resolveAddr s baseReg moffset
    loadAt a = maybe (Interval minBound maxBound) id $
      bitValuesToInterval64 $ fromBytesLE $ map (readByte s) [a .. a + byteWidthOf bsize - 1]

-- Jump-comparison narrowing ---------------------------------------------------------------------

applyJcmp :: Jcmp -> Interval64 -> Interval64 -> Interval64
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

-- for narrowing the *other* operand: "dst > src" also tells us "src < dst", etc. (distinct from
-- Ebpf.Cfg's `neg`, which computes the logical negation for the false-branch edge, not this.)
flipJcmp :: Jcmp -> Jcmp
flipJcmp Jgt  = Jlt
flipJcmp Jlt  = Jgt
flipJcmp Jge  = Jle
flipJcmp Jle  = Jge
flipJcmp Jsgt = Jslt
flipJcmp Jslt = Jsgt
flipJcmp Jsge = Jsle
flipJcmp Jsle = Jsge
flipJcmp Jeq  = Jeq
flipJcmp Jne  = Jne
flipJcmp Jset = Jset

-- Top-level dispatch ------------------------------------------------------------------------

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
  -- unreachable given how Ebpf.Cfg builds the CFG: JCond becomes Assert/Assert-negated edges,
  -- Jmp becomes Unconditional, and Exit has no outgoing edge at all -- kept only for totality.
  Jmp _                             -> s
  JCond {}                          -> s
  Exit                              -> s
evaluateTransition s (Assert jcmp reg regimm) =
  let dst = regInterval s reg
      src = regOrImmInterval s regimm
      narrowedDst = applyJcmp jcmp dst src
  in case regimm of
       Imm _   -> setReg reg narrowedDst s
       R src'  -> setReg src' (applyJcmp (flipJcmp jcmp) src dst) (setReg reg narrowedDst s)
