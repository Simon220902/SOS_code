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

-- bitmask for the right-hand side of shift operations
shiftMask :: Num a => BSize -> a
shiftMask B64 = 0x3F
shiftMask B32 = 0x1F
shiftMask B16 = 0x1F
shiftMask B8  = 0x1F

maskShiftAmount :: (Bits a, Eq a, Num a) => a -> a -> a -> (a, a)
maskShiftAmount mask lo hi
  | (lo .&. complement mask) == (hi .&. complement mask) = (lo .&. mask, hi .&. mask)
  | otherwise                                             = (0, mask)

-- when doing bitwise operations on 32 bit values, the top part of the register is 0'd out.
truncateToU32 :: Interval64 -> Interval64
truncateToU32 Bottom = Bottom
truncateToU32 (Interval lo hi) = Interval lo' hi'
  where (lo', hi') = maskShiftAmount (0xFFFFFFFF :: Int64) lo hi

lsh :: BSize -> Interval64 -> Interval64 -> Interval64
lsh _ Bottom _ = Bottom
lsh _ _ Bottom = Bottom
lsh bsize (Interval a b) (Interval min2 max2) =
  safeInterval [ toInteger a * 2 ^ toInteger i1, toInteger a * 2 ^ toInteger i2
               , toInteger b * 2 ^ toInteger i1, toInteger b * 2 ^ toInteger i2 ]
  where
    (i1, i2) = maskShiftAmount (shiftMask bsize) min2 max2

arsh :: (Ord a, Bounded a, Integral a, Bits a) => BSize -> Interval a -> Interval a -> Interval a
arsh _ Bottom _ = Bottom
arsh _ _ Bottom = Bottom
arsh bsize (Interval a b) (Interval min2 max2) =
  Interval (minimum vals) (maximum vals)
  where
    (i1, i2) = maskShiftAmount (shiftMask bsize) min2 max2
    vals = [a `div` 2^i1, a `div` 2^i2, b `div` 2^i1, b `div` 2^i2]

rsh :: (Ord a, Bounded a, Integral a, Bits a) => BSize -> Interval a -> Interval a -> Interval a
rsh _ Bottom _ = Bottom
rsh _ _ Bottom = Bottom
rsh bsize (Interval min1 max1) (Interval min2 max2)
  | min1 >= 0 && max1 >= 0          = Interval (shiftRL min1 i2) (shiftRL max1 i1) -- positive case (basically same as arsh)
  | min1 < 0 && max1 < 0            = negativeRange -- regative case
  | otherwise                       = if i1 == 0 then Interval min1 maxBound else Interval 0 maxBound -- mixed case
  where
    (i1, i2) = maskShiftAmount (shiftMask bsize) min2 max2
    negativeRange
      | i1 == 0 && i2 == 0 = Interval min1 max1
      | i1 == 0            = join (Interval min1 max1) (Interval (shiftRL min1 i2) (shiftRL max1 iPos1))
      | otherwise          = Interval (shiftRL min1 i2) (shiftRL max1 i1)
    iPos1 = max i1 1

-- logical right shift helper
shiftRL a b
    | b == 0    = a
    | a >= 0    = a `div` 2^(mask b)
    | b == 1    = mask (a `div` 2)
    | otherwise = (mask (a `div` 2)) `div` 2^(mask (b-1))
  where
    mask c = if c >= 0 then c else (c + maxBound + 1) -- equivalent to masking out the sign bit as per ebpf docs