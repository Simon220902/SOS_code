module Ebpf.IntervalBits
  ( interval64ToBitValues
  , bitValuesToInterval64
  , bitValuesToIntervalK
  )
where

import Data.Int (Int64)
import Data.Bits (testBit)

import Ebpf.Asm (BSize(..))
import Ebpf.Interval
import Ebpf.BitValues (BitValues(..))

interval64ToBitValues :: Interval64 -> BitValues
interval64ToBitValues Bottom = BitValues []
interval64ToBitValues (Interval lowerBound upperBound) =
  if (isLowerNeg && isUpperNeg || (not isLowerNeg && not isUpperNeg))
  then
    let lowerBoundBits = bitsOf lowerBound
        upperBoundBits = bitsOf upperBound
        -- once upper/lower disagree at some bit, everything from there on is unknown.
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
      bitsOf :: Int64 -> [Int64]
      bitsOf x = reverse [if testBit x i then 1 else 0 | i <- [0 .. 63]]

bitValuesToInterval64 :: BitValues -> Maybe Interval64
bitValuesToInterval64 (BitValues bvals) =
  if length bvals /= 64 then Nothing
  else Just $ fmap fromInteger $ bitValuesToIntervalK (BitValues bvals)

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