-- Shift operators (Lsh/Rsh/Arsh). Unlike the bitwise ops in Ebpf.BitValues, shifts are exact
-- arithmetic on the value (multiply/floor-divide by a power of two, plus masking the shift
-- count), so they're modeled directly on Interval rather than round-tripping through the bit
-- domain -- see the discussion on `lsh`/`rsh`/`arsh` for why that round trip would only cost
-- precision here for no benefit.
module Ebpf.Shift
  ( shiftMask
  , maskShiftAmount
  , truncateToU32
  , lsh
  , arsh
  , rsh
  , shiftRL
  )
where

import Data.Int (Int64)
import Data.Bits

import Ebpf.Asm (BSize(..))
import Ebpf.Lattice (join)
import Ebpf.Interval

-- per the kernel's eBPF ISA spec: "BPF_LSH | dst <<= (src & mask)", "BPF_RSH | dst >>= (src & mask)",
-- "BPF_ARSH | sign extending dst >>= (src & mask)", mask = 0x3F for 64-bit ops, 0x1F for 32-bit ops.
-- B8/B16 are invalid operand sizes for any Binary ALU op (see wellformed in Asm.hs), so only
-- B32/B64 matter here; the other two cases are kept only so the function stays total.
shiftMask :: Num a => BSize -> a
shiftMask B64 = 0x3F
shiftMask B32 = 0x1F
shiftMask B16 = 0x1F
shiftMask B8  = 0x1F

-- `.&. mask` isn't monotonic (e.g. 63 .&. 0x3F = 63 but 64 .&. 0x3F = 0), so a shift-count range
-- can only be masked bound-by-bound when both ends land in the same "block" of mask+1 values;
-- otherwise the masked amount could be anywhere in [0,mask], so that's the sound answer.
maskShiftAmount :: (Bits a, Eq a, Num a) => a -> a -> a -> (a, a)
maskShiftAmount mask lo hi
  | (lo .&. complement mask) == (hi .&. complement mask) = (lo .&. mask, hi .&. mask)
  | otherwise                                             = (0, mask)

-- BPF_ALU (32-bit) ops zero the upper 32 bits of the result (and, per the spec's own examples,
-- implicitly of both operands too: "dst = (u32) dst + (u32) src"). Zeroing upper bits is exactly
-- "mask with 0xFFFFFFFF", which has the identical non-monotonicity hazard as shift-count masking
-- (e.g. an interval straddling 2^32), so this reuses the same block-check helper.
truncateToU32 :: Interval64 -> Interval64
truncateToU32 Bottom = Bottom
truncateToU32 (Interval lo hi) = Interval lo' hi'
  where (lo', hi') = maskShiftAmount (0xFFFFFFFF :: Int64) lo hi

-- old version computed corners directly in Int64: maskShiftAmount's [0,mask] fallback (whenever
-- the raw shift-count bounds land in different masking blocks, which even a fairly narrow range
-- can do) puts a shift-by-63 on the table, and shifting by 63 overflows Int64 for any nonzero
-- value, since 2^63 alone already exceeds it -- silently wrapping rather than being caught.
-- Property-tested example: lsh B64 [41,409] [-95,-37] wrapped to [minBound,409].
-- lsh :: (Ord a, Bounded a, Integral a, Bits a) => BSize -> Interval a -> Interval a -> Interval a
-- lsh _ Bottom _ = Bottom
-- lsh _ _ Bottom = Bottom
-- lsh bsize (Interval a b) (Interval min2 max2) =
--   Interval (minimum vals) (maximum vals)
--   where
--     (i1, i2) = maskShiftAmount (shiftMask bsize) min2 max2
--     vals = [a * 2^i1, a * 2^i2, b * 2^i1, b * 2^i2]

-- corners computed exactly as Integer (see safeInterval), so a shift whose true result doesn't
-- fit in Int64 honestly falls back to Top instead of wrapping.
lsh :: BSize -> Interval64 -> Interval64 -> Interval64
lsh _ Bottom _ = Bottom
lsh _ _ Bottom = Bottom
lsh bsize (Interval a b) (Interval min2 max2) =
  safeInterval [ toInteger a * 2 ^ toInteger i1, toInteger a * 2 ^ toInteger i2
               , toInteger b * 2 ^ toInteger i1, toInteger b * 2 ^ toInteger i2 ]
  where
    (i1, i2) = maskShiftAmount (shiftMask bsize) min2 max2

-- arithmetic right shift is floor division by 2^i; Haskell's `div` already rounds toward -infinity
-- for negative numerators, matching two's-complement arithmetic shift, and div by a fixed positive
-- constant is monotonic, so per-corner is exact (not just a sound over-approximation).
arsh :: (Ord a, Bounded a, Integral a, Bits a) => BSize -> Interval a -> Interval a -> Interval a
arsh _ Bottom _ = Bottom
arsh _ _ Bottom = Bottom
arsh bsize (Interval a b) (Interval min2 max2) =
  Interval (minimum vals) (maximum vals)
  where
    (i1, i2) = maskShiftAmount (shiftMask bsize) min2 max2
    vals = [a `div` 2^i1, a `div` 2^i2, b `div` 2^i1, b `div` 2^i2]

-- old version had two independent bugs in the min1<0 && max1<0 branch:
--
-- 1. Its corners were simply swapped relative to the (correct) non-negative branch just above --
--    shiftRL is monotonically increasing in the value and decreasing in the shift amount in
--    *both* branches (unsigned reinterpretation shifts every value by the same +2^64, which
--    preserves relative order, it doesn't invert it, despite what the old comment claimed), so
--    the min/max corners should have matched the non-negative branch's pattern and didn't.
--    Property-tested example with no transition involved at all (fixed shift amount 2):
--    rsh B64 [-100,-50] [2,2] gave Interval 4611686018427387891 4611686018427387879 -- inverted.
--
-- 2. For a fixed negative value, the *signed* result of a logical shift isn't monotonic across
--    the shift range: shifting by 0 leaves it negative, but shifting by *any* amount >= 1
--    always clears the sign bit (logical shift always fills the vacated top bit with 0), so
--    bounding by just the two corner shift-amounts could miss that jump entirely. The
--    transition isn't value-dependent, though -- it's always exactly between i=0 and i=1, which
--    is what negativeRange below uses.
-- rsh :: (Ord a, Bounded a, Integral a, Bits a) => BSize -> Interval a -> Interval a -> Interval a
-- rsh _ Bottom _ = Bottom
-- rsh _ _ Bottom = Bottom
-- rsh bsize (Interval min1 max1) (Interval min2 max2)
--   | min1 >= 0 && max1 >= 0          = Interval (shiftRL min1 i2) (shiftRL max1 i1)
--   | min1 < 0 && max1 < 0            = Interval (shiftRL max1 i1) (shiftRL min1 i2)
--   | otherwise {- min1<0, max1>=0 -} = Interval 0 maxBound
--   where (i1, i2) = maskShiftAmount (shiftMask bsize) min2 max2

rsh :: (Ord a, Bounded a, Integral a, Bits a) => BSize -> Interval a -> Interval a -> Interval a
rsh _ Bottom _ = Bottom
rsh _ _ Bottom = Bottom
rsh bsize (Interval min1 max1) (Interval min2 max2)
  | min1 >= 0 && max1 >= 0          = Interval (shiftRL min1 i2) (shiftRL max1 i1)
  | min1 < 0 && max1 < 0            = negativeRange
  -- min1<0, max1>=0: same shift-by-0 hazard as negativeRange below -- if the (masked) shift
  -- range can be exactly 0, the negative part of the value range is left completely unchanged
  -- by that possibility, which [0,maxBound] alone doesn't cover. Property-tested example:
  -- rsh B32 [-522879,265494] [10,96] masks to a shift range including 0 (96 & 0x1F = 0), so
  -- shift-by-0 on the concrete value -522879 gives -522879 back, outside [0,maxBound].
  | otherwise                        = if i1 == 0 then Interval min1 maxBound else Interval 0 maxBound
  where
    (i1, i2) = maskShiftAmount (shiftMask bsize) min2 max2
    -- shifting a negative value by 0 leaves it unchanged (still negative); shifting by *any*
    -- amount >= 1 always clears the sign bit, so the transition is always exactly between i=0
    -- and i=1, regardless of the value. Each side, when it applies, is monotonic the same way
    -- the non-negative branch above is, so the two contributions just need joining when the
    -- shift range spans both sides of the transition (i1 == 0 and i2 >= 1).
    negativeRange
      | i1 == 0 && i2 == 0 = Interval min1 max1
      | i1 == 0            = join (Interval min1 max1) (Interval (shiftRL min1 i2) (shiftRL max1 iPos1))
      | otherwise           = Interval (shiftRL min1 i2) (shiftRL max1 i1)
    iPos1 = max i1 1

-- logical right shift helper, can't get types working correctly
shiftRL a b
    | b == 0    = a
    | a >= 0    = a `div` 2^(mask b)
    | b == 1    = mask (a `div` 2)
    | otherwise = (mask (a `div` 2)) `div` 2^(mask (b-1))
  where
    mask c = if c >= 0 then c else (c + maxBound + 1) -- equivalent to masking out the sign bit as per ebpf docs
