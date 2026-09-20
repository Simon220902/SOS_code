{-
  Utilities:
  - Define bit-mask representation.
  - Interval64 -> bit-mask
  - bit-mask -> Interval64
  - Interval64 -> Interval32 (maybe via. bit-mask -> Interval32)

Obervation:
only memory ops can be both 8bit and 16bit.
No binary ops can be neither 8bit nor 16bit.
Only unary op Neg can be 16bit (all others can be neither).
 -}

-- Conversions between the Interval and BitValues domains, plus the two ops (le/be) that only
-- make sense once you're thinking in terms of individual bytes: an endianness swap is a
-- permutation of bit *positions*, not a value computation, which is exactly what the bit domain
-- is for (see Ebpf.Shift's header comment for the contrast with shifts, which don't need it).
module Ebpf.IntervalBits
  ( interval64ToBitValues
  , bitValuesToInterval64
  , bitValuesToIntervalK
  , changeEndianess
  , le
  , be
  )
where

import Data.Int (Int64)
import Data.Bits (testBit)

import Ebpf.Asm (BSize(..))
import Ebpf.Interval
import Ebpf.BitValues (BitValues(..))

interval64ToBitValues :: Interval64 -> BitValues
interval64ToBitValues Bottom = BitValues [] -- TODO Figure out what is the bottom for BitValues and or how to handle errors in general across these functions
interval64ToBitValues (Interval lowerBound upperBound) =
  if (isLowerNeg && isUpperNeg || (not isLowerNeg && not isUpperNeg))
  then
    let lowerBoundBits = bitsOf lowerBound
        upperBoundBits = bitsOf upperBound
        -- once upper/lower disagree at some bit, everything from there on is unknown. `scanl`
        -- produces one extra (seed) element up front, so without `tail` every bit's flag was
        -- actually the *previous* bit's, and the seed `True` forced the very first bit unknown
        -- unconditionally -- even a single-point interval lost precision it shouldn't have.
        unknownBits =
          tail $ scanl (\ acc  bit -> acc || bit) False $
            map (uncurry (/=)) (zip upperBoundBits lowerBoundBits)
        knownBits = map not unknownBits
        is1Bits = map (\(upperBit, known) -> if known then upperBit == 1 else False) (zip upperBoundBits knownBits)
    in BitValues $ zip is1Bits unknownBits
  else BitValues []
    where
      isNegative x = x < 0
      isLowerNeg = isNegative lowerBound
      isUpperNeg = isNegative upperBound
      -- old version computed 2^i at type Int64, and 2^63 :: Int64 itself overflows (wraps to
      -- minBound), which corrupted exactly the MSB/sign-bit slot after the reverse below.
      -- bitsOf :: Int64 -> [Int64]
      -- bitsOf x = reverse [(x `div` 2^i) `mod` 2 | i <- [(0 :: Int64) .. 63]]
      bitsOf :: Int64 -> [Int64]
      bitsOf x = reverse [if testBit x i then 1 else 0 | i <- [0 .. 63]]

bitValuesToInterval64 :: BitValues -> Maybe Interval64
bitValuesToInterval64 (BitValues bvals) =
  if length bvals /= 64 then Nothing
  else Just $ fmap fromInteger $ bitValuesToIntervalK (BitValues bvals)

-- old version weighted the sign bit by -2^numbits, but an n-bit two's complement sign bit's
-- weight is -2^(n-1), not -2^n -- e.g. a 1-bit value with its (only) bit set should be -1
-- (-2^0), not -2. Only manifests when the sign bit is actually set, so it stayed hidden through
-- x=0 and x=1 and only surfaced testing x=-1: interval64ToBitValues/bitValuesToInterval64 on -1
-- round-tripped to maxBound instead of -1.
-- bitValuesToIntervalK :: BitValues -> Interval Integer
-- bitValuesToIntervalK (BitValues []) = Bottom
-- bitValuesToIntervalK (BitValues ((is1MostSig, isUnknownMostSig) : rest)) =
--   Interval lowerBound upperbound
--   where
--     boolToInteger b = if b then 1 else 0
--     numbits = 1 + length rest
--
--     bitsToInteger :: [Integer] -> Integer
--     bitsToInteger bits = snd $ foldr (\ bit (i, s) -> (i + 1, s + bit * 2^i)) (0 :: Integer, 0) bits
--     lowerBound =
--       -2^numbits * (boolToInteger $ is1MostSig || isUnknownMostSig) + bitsToInteger lowerBoundRestBits
--       where
--         lowerBoundRestBits = map boolToInteger (map fst rest)
--     upperbound =
--       -2^numbits * (boolToInteger is1MostSig) + bitsToInteger upperBoundRestBits
--       where
--         upperBoundRestBits = map boolToInteger (map (uncurry (||)) rest)

bitValuesToIntervalK :: BitValues -> Interval Integer
bitValuesToIntervalK (BitValues []) = Bottom
bitValuesToIntervalK (BitValues ((is1MostSig, isUnknownMostSig) : rest)) =
  Interval lowerBound upperbound
  where
    boolToInteger b = if b then 1 else 0
    numbits = 1 + length rest
    signWeight = 2 ^ (numbits - 1)

    bitsToInteger :: [Integer] -> Integer
    bitsToInteger bits = snd $ foldr (\ bit (i, s) -> (i + 1, s + bit * 2^i)) (0 :: Integer, 0) bits
    lowerBound =
      -signWeight * (boolToInteger $ is1MostSig || isUnknownMostSig) + bitsToInteger lowerBoundRestBits
      where
        lowerBoundRestBits = map boolToInteger (map fst rest)
    upperbound =
      -signWeight * (boolToInteger is1MostSig) + bitsToInteger upperBoundRestBits
      where
        upperBoundRestBits = map boolToInteger (map (uncurry (||)) rest)

-- old version hardcoded B64 (so le16/le32/be16/be32 would've byte-swapped all 8 bytes instead of
-- just the requested width), and fell back to Bottom on a lossy round-trip (e.g. an interval
-- straddling zero, which interval64ToBitValues can't represent precisely) -- Bottom means
-- "unreachable", which is unsound for a value that's actually a normal reachable interval; the
-- sound fallback there is Top, matching how every other "can't say anything precise" case in
-- this file is handled.
-- le :: Interval64 -> Interval64
-- le Bottom = Bottom
-- le i = maybe Bottom id $ bitValuesToInterval64 $ changeEndianess B64 $ interval64ToBitValues i
-- be :: Interval64 -> Interval64
-- be Bottom = Bottom
-- be i = maybe Bottom id $ bitValuesToInterval64 $ changeEndianess B64 $ interval64ToBitValues i

-- to little endian, we basically lose all info
le :: BSize -> Interval64 -> Interval64
le _ Bottom = Bottom
le bsize i =
  maybe (Interval minBound maxBound) id $
    bitValuesToInterval64 $ changeEndianess bsize $ interval64ToBitValues i

-- to big endian, we basically lose all info
be :: BSize -> Interval64 -> Interval64
be _ Bottom = Bottom
be bsize i =
  maybe (Interval minBound maxBound) id $
    bitValuesToInterval64 $ changeEndianess bsize $ interval64ToBitValues i

-- only the low BSize bytes get their byte order swapped; higher bytes are untouched
changeEndianess :: BSize -> BitValues -> BitValues
changeEndianess bsize (BitValues bits) = BitValues $ upper ++ helper [] lower
  where
    (upper, lower) = splitAt (length bits - 8 * byteWidth bsize) bits
    byteWidth B16 = 2
    byteWidth B32 = 4
    byteWidth B64 = 8
    byteWidth B8  = 1 -- invalid for Le/Be per wellformed, kept for completeness

    helper rest bits@(b1:b2:b3:b4:b5:b6:b7:b8:[]) = bits ++ (helper [] $ reverse rest) -- Very inefficient but I think it should work?
    helper rest (b:bs) = helper (b : rest) bs
    helper [] [] = []
    helper _ _ = undefined
