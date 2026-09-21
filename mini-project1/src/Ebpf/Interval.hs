module Ebpf.Interval
  ( Interval(..)
  , Interval64
  , Interval8
  , addition
  , subtraction
  , multiplication
  , division
  , modulo
  , neg
  , toUnsignedBounds
  , fromUnsignedBounds
  , safeInterval
  )
where

import Data.Int (Int64, Int8)
import Data.Word (Word64)

import Ebpf.Lattice

data Interval a
  = Bottom
  | Interval a a
  deriving (Eq, Show)

instance Functor Interval where
  fmap _ Bottom = Bottom
  fmap f (Interval lower upper) = Interval (f lower) (f upper)

type Interval64 = Interval Int64
type Interval8 = Interval Int8

instance (Ord a, Bounded a) => Lattice (Interval a) where
  bottom = Bottom

  join Bottom y = y
  join x Bottom = x
  join (Interval lo1 hi1) (Interval lo2 hi2) =
    Interval (min lo1 lo2) (max hi1 hi2)

  leq Bottom _ = True
  leq _ Bottom = False
  leq (Interval lo1 hi1) (Interval lo2 hi2) =
    lo2 <= lo1 && hi1 <= hi2

-- handles range over/underflows
safeInterval :: [Integer] -> Interval64
safeInterval vals = case mapM safe64 vals of
  Just xs -> Interval (minimum xs) (maximum xs)
  Nothing -> Interval minBound maxBound
  where
    safe64 n
      | n >= toInteger (minBound :: Int64) && n <= toInteger (maxBound :: Int64) = Just (fromInteger n)
      | otherwise = Nothing

addition :: Interval64 -> Interval64 -> Interval64
addition Bottom y = y
addition x Bottom = x
addition (Interval min1 max1) (Interval min2 max2) =
  safeInterval [toInteger min1 + toInteger min2, toInteger max1 + toInteger max2]

subtraction :: Interval64 -> Interval64 -> Interval64
subtraction Bottom y = neg y
subtraction x Bottom = x
subtraction (Interval min1 max1) (Interval min2 max2) =
  safeInterval [toInteger min1 - toInteger max2, toInteger max1 - toInteger min2]

multiplication :: Interval64 -> Interval64 -> Interval64
multiplication Bottom _ = Bottom
multiplication _ Bottom = Bottom
multiplication (Interval min1 max1) (Interval min2 max2) =
  safeInterval [ toInteger min1 * toInteger min2, toInteger min1 * toInteger max2
               , toInteger max1 * toInteger min2, toInteger max1 * toInteger max2 ]

-- unary negation
neg :: Interval64 -> Interval64
neg Bottom = Bottom
neg (Interval min1 max1) = safeInterval [negate (toInteger max1), negate (toInteger min1)]

toUnsignedBounds :: Interval64 -> Interval Word64
toUnsignedBounds Bottom = Bottom
toUnsignedBounds (Interval lo hi)
  | (lo < 0) == (hi < 0)  = Interval (fromIntegral lo) (fromIntegral hi)
  | otherwise = Interval 0 maxBound

fromUnsignedBounds :: (Word64, Word64) -> Interval64
fromUnsignedBounds (lo, hi)
  | (lo > wMax) == (hi > wMax) = Interval (fromIntegral lo) (fromIntegral hi)
  | otherwise                   = Interval minBound maxBound -- straddles the Int64 boundary; overestimate
  where wMax = fromIntegral (maxBound :: Int64) :: Word64

-- division is unsigned and division by 0 is 0 per. eBPF ISA .
division :: Interval64 -> Interval64 -> Interval64
division Bottom _ = Bottom
division _ Bottom = Bottom
division dst src =
  case (toUnsignedBounds dst, toUnsignedBounds src) of
    (Interval dLo dHi, Interval sLo sHi) -> join zeroCase normalCase
      where
        zeroCase = if sLo == 0 then Interval 0 0 else Bottom
        nzLo = max sLo 1
        normalCase
          | nzLo > sHi = Bottom
          | otherwise  = fromUnsignedBounds (minimum qs, maximum qs)
          where qs = [dLo `div` nzLo, dLo `div` sHi, dHi `div` nzLo, dHi `div` sHi]
    _ -> Bottom

-- modulo is unsigned per. eBPF ISA
modulo :: Interval64 -> Interval64 -> Interval64
modulo Bottom _ = Bottom
modulo _ Bottom = Bottom
modulo dst src =
  case (toUnsignedBounds dst, toUnsignedBounds src) of
    (Interval min1 max1, Interval min2 max2) -> join zeroCase normalCase
      where
        zeroCase = if min2 == 0 then dst else Bottom
        nonzeroMin = max min2 1
        normalCase
          | nonzeroMin > max2 = Bottom
          | max1 < nonzeroMin = fromUnsignedBounds (min1, max1) -- dividend smaller than smallest nonzero divisor
          | max1 < max2  = fromUnsignedBounds (0, max1)
          | otherwise  = fromUnsignedBounds (0, max2 - 1)
    _ -> Bottom
