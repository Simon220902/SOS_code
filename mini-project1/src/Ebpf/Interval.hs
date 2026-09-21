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
  -- fmap :: (a -> b) -> f a -> f b
  fmap _ Bottom = Bottom
  fmap f (Interval lower upper) = Interval (f lower) (f upper)

type Interval64 = Interval Int64
type Interval8 = Interval Int8

instance (Ord a, Bounded a) => Lattice (Interval a) where
  bottom = Bottom

  join Bottom y = y
  join x Bottom = x
  join (Interval lo1 hi1) (Interval lo2 hi2) =
    Interval (min lo1 lo2) (max hi1 hi2)      -- needs Ord a

  leq Bottom _ = True
  leq _ Bottom = False
  leq (Interval lo1 hi1) (Interval lo2 hi2) =
    lo2 <= lo1 && hi1 <= hi2                  -- needs Ord a

-- old versions computed corners directly in Int64, so a genuine overflow (e.g. minBound + a
-- negative number, or two large factors multiplied together) silently wrapped to whatever
-- Int64's native modular arithmetic produced, rather than being caught -- see safeInterval below.
-- addition :: (Ord a, Bounded a, Num a) => Interval a -> Interval a -> Interval a
-- addition Bottom y = y
-- addition x Bottom = x
-- addition (Interval min1 max1) (Interval min2 max2) =
--   Interval (min1+min2) (max1+max2)
-- subtraction :: (Ord a, Bounded a, Num a) => Interval a -> Interval a -> Interval a
-- subtraction Bottom (Interval a b) =  Interval (-b) (-a)
-- subtraction x Bottom = x
-- subtraction (Interval min1 max1) (Interval min2 max2) =
--   Interval (min1-max2) (max1-min2)
-- multiplication :: (Ord a, Bounded a, Num a) => Interval a -> Interval a -> Interval a
-- multiplication Bottom _ = Bottom
-- multiplication _ Bottom = Bottom
-- multiplication (Interval min1 max1) (Interval min2 max2) =
--   Interval (minimum products) (maximum products)
--   where products = [min1*min2, min1*max2, max1*min2, max1*max2]
-- neg :: (Ord a, Bounded a, Num a) => Interval a -> Interval a
-- neg Bottom = Bottom
-- neg (Interval min1 max1) = Interval (-max1) (-min1)

-- computes every corner exactly as Integer (arbitrary precision, so no wraparound is even
-- possible during the check itself), and only narrows back down to Int64 if *every* corner
-- actually fits; otherwise honestly gives up to Top rather than returning whatever Int64's
-- native wraparound happens to produce. Bottom is not itself a "corner", callers filter it out.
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

-- old version used signed Int64 `div`, but the eBPF ISA has no signed division instruction:
-- BPF_DIV is defined as unsigned, and (unlike this) division by zero is defined to yield exactly
-- 0, not undefined behaviour.
-- division :: (Ord a, Bounded a, Integral a) => Interval a -> Interval a -> Interval a
-- division Bottom _ = Bottom
-- division _ Bottom = Bottom
-- division (Interval min1 max1) (Interval min2 max2)
--   | min2 <= 0 && 0 <= max2 = Interval minBound maxBound
--   | otherwise               = Interval (minimum quotients) (maximum quotients)
--   where quotients = [min1 `div` min2, min1 `div` max2, max1 `div` min2, max1 `div` max2]

-- fromIntegral :: Int64 -> Word64 is an exact reinterpretation of the same 64 bits (no bit
-- manipulation, unlike le/be's byte-swap), and it preserves ordering as long as both bounds have
-- the same sign (both get shifted by the same +2^64); a zero-straddling interval splits into two
-- disjoint Word64 ranges instead, so that case is reported as Nothing.
toUnsignedBounds :: Interval64 -> Interval Word64
toUnsignedBounds Bottom = Bottom
toUnsignedBounds (Interval lo hi)
  | (lo < 0) == (hi < 0)  = Interval (fromIntegral lo) (fromIntegral hi)
  | otherwise = Interval 0 maxBound

-- the reverse direction has the exact same straddling hazard: a Word64 result range that spans
-- the point where the Int64 reinterpretation flips sign (2^63) can't be converted bound-by-bound
-- either, for the same reason toUnsignedBounds above only handles the same-sign input case.
fromUnsignedBounds :: (Word64, Word64) -> Interval64
fromUnsignedBounds (lo, hi)
  | (lo > wMax) == (hi > wMax) = Interval (fromIntegral lo) (fromIntegral hi)
  | otherwise                   = Interval minBound maxBound -- straddles the Int64 boundary; overestimate
  where wMax = fromIntegral (maxBound :: Int64) :: Word64

-- per the kernel's eBPF ISA spec: "BPF_DIV | dst = (src != 0) ? (dst / src) : 0" -- unsigned
-- division, and division by zero is defined to yield exactly 0, not undefined behaviour.
division :: Interval64 -> Interval64 -> Interval64
division Bottom _ = Bottom
division _ Bottom = Bottom
division dst src =
  case (toUnsignedBounds dst, toUnsignedBounds src) of -- TODO possibly wrong, shouldn't negative numbers just become large unsigned ones?
    (Interval dLo dHi, Interval sLo sHi) -> join zeroCase normalCase
      where
        zeroCase = if sLo == 0 then Interval 0 0 else Bottom
        nzLo = max sLo 1
        normalCase
          | nzLo > sHi = Bottom -- divisor range was {0} only
          | otherwise  = fromUnsignedBounds (minimum qs, maximum qs)
          where qs = [dLo `div` nzLo, dLo `div` sHi, dHi `div` nzLo, dHi `div` sHi]
    _ -> Bottom -- dst or src straddles zero as unsigned; overestimate for now

-- old version used signed Int64 `mod` with recursive negative-range handling, but the eBPF ISA
-- has no signed modulo instruction: BPF_MOD is unsigned, and (unlike this) modulo by zero is
-- defined to leave dst unchanged, not undefined behaviour.
-- modulo :: (Ord a, Bounded a, Num a) => Interval a -> Interval a -> Interval a
-- modulo Bottom _ = Bottom
-- modulo _ Bottom = Bottom
-- modulo (Interval min1 max1) (Interval  min2 max2)
--   | max2 < 0                       = modulo (Interval min1 max1) (Interval (abs max2) (abs min2))
--   | min2 < 0                       = modulo (Interval min1 max1) (Interval 0 (max (abs min2) (abs max2)))
--   | min1 < 0 || max1 < 0           = Interval minBound maxBound
--   | abs max1 < min2                = Interval min1 max1
--   | abs max1 < max2                = Interval 0 max1
--   | otherwise                  = Interval 0 (max2-1)

-- per the kernel's eBPF ISA spec: "BPF_MOD | dst = (src != 0) ? (dst % src) : dst" -- unsigned
-- modulo, and modulo by zero is defined to leave dst unchanged, not undefined behaviour.
modulo :: Interval64 -> Interval64 -> Interval64
modulo Bottom _ = Bottom
modulo _ Bottom = Bottom
modulo dst src =
  case (toUnsignedBounds dst, toUnsignedBounds src) of
    (Interval dLo dHi, Interval sLo sHi) -> join zeroCase normalCase
      where
        zeroCase = if sLo == 0 then dst else Bottom
        nzLo = max sLo 1
        normalCase
          | nzLo > sHi = Bottom -- divisor range was {0} only
          | dHi < nzLo = fromUnsignedBounds (dLo, dHi) -- dividend always smaller than smallest nonzero divisor
          | dHi < sHi  = fromUnsignedBounds (0, dHi)
          | otherwise  = fromUnsignedBounds (0, sHi - 1)
    _ -> Bottom -- dst or src straddles zero as unsigned; overestimate for now
