-- Jump-comparison narrowing operators: given the intervals of the two operands compared by a
-- JCond, each of these computes the narrowed interval for the *first* operand assuming the
-- comparison held. Used both directly and via Ebpf.EvaluateTransition's Assert handling (which
-- also applies the flipped comparison to narrow the second operand).
module Ebpf.Compare
  ( jeq
  , jgt
  , jge
  , jlt
  , jle
  , jset
  , jne
  , jsgt
  , jsge
  , jslt
  , jsle
  )
where

import Ebpf.Interval

jeq :: (Ord a, Bounded a) => Interval a -> Interval a -> Interval a
jeq Bottom _ = Bottom
jeq _ Bottom = Bottom
jeq (Interval min1 max1) (Interval min2 max2)
  | max1 < min2      = Bottom -- non-overlapping ranges
  | max2 < min1      = Bottom -- non-overlapping ranges
  | otherwise    = Interval (max min1 min2) (min max1 max2) -- intersection

-- unsigned
jgt :: (Ord a, Bounded a, Num a) => Interval a -> Interval a -> Interval a
jgt Bottom _ = Bottom
jgt _ Bottom = Bottom
jgt (Interval min1 max1) (Interval min2 max2)
  | min1 >= 0 && min2 >= 0   = jsgt (Interval min1 max1) (Interval min2 max2) -- if they're both positive we can use the signed version
  | otherwise                = Interval minBound maxBound                     -- otherwise (one or both ranges are partially or fully negative), it's difficult to infer anything

-- unsigned
jge :: (Ord a, Bounded a, Num a) => Interval a -> Interval a -> Interval a
jge Bottom _ = Bottom
jge _ Bottom = Bottom
jge (Interval min1 max1) (Interval min2 max2)
  | min1 >= 0 && min2 >= 0   = jsge (Interval min1 max1) (Interval min2 max2)  -- if they're both positive we can use the signed version
  | otherwise                = Interval minBound maxBound                      -- otherwise (one or both ranges are partially or fully negative), it's difficult to infer anything

-- unsigned
jlt :: (Ord a, Bounded a, Num a) => Interval a -> Interval a -> Interval a
jlt Bottom _ = Bottom
jlt _ Bottom = Bottom
jlt (Interval min1 max1) (Interval min2 max2)
  | min1 >= 0 && min2 >= 0   = jslt (Interval min1 max1) (Interval min2 max2)  -- if they're both positive we can use the signed version
  | otherwise                = Interval minBound maxBound                      -- otherwise (one or both ranges are partially or fully negative), it's difficult to infer anything

-- unsigned
jle :: (Ord a, Bounded a, Num a) => Interval a -> Interval a -> Interval a
jle Bottom _ = Bottom
jle _ Bottom = Bottom
jle (Interval min1 max1) (Interval min2 max2)
  | min1 >= 0 && min2 >= 0   = jsle (Interval min1 max1) (Interval min2 max2)  -- if they're both positive we can use the signed version
  | otherwise                = Interval minBound maxBound                      -- otherwise (one or both ranges are partially or fully negative), it's difficult to infer anything

-- bitwise and?
jset :: (Ord a, Bounded a) => Interval a -> Interval a -> Interval a
jset Bottom _ = Bottom
jset _ Bottom = Bottom
jset (Interval min1 max1) (Interval min2 max2) = Interval min1 max1 -- we can't realistically gain information here

jne :: (Ord a, Bounded a, Num a) => Interval a -> Interval a -> Interval a
jne Bottom _ = Bottom
jne _ Bottom = Bottom
jne (Interval min1 max1) (Interval min2 max2)
  | min1 == max1 && min2 == max2 && min1 == min2  = Bottom                   -- if the values are equal they cannot be not equal
  | min1 == min2 && min2 == max2                  = Interval (min1 + 1) max1 -- for example [2,4] != [2,2] -> [3,4]
  | max1 == max2 && min2 == max2                  = Interval min1 (max1 - 1) -- for example, [2,4] != [4,4] -> [2,3]
  | otherwise                                     = Interval min1 max1       -- no info gained

-- each of these four narrows interval1 down to the values that could satisfy the comparison
-- against interval2; when NO value in interval1 could possibly satisfy it (e.g. interval1 is
-- entirely below interval2 for jsgt), the narrowed lower/upper bound overshoots past the other
-- bound instead of landing inside it, which built an inverted (lo > hi) interval rather than the
-- correct Bottom (no valid narrowing / this branch is unreachable).
jsgt :: (Ord a, Bounded a, Num a) => Interval a -> Interval a -> Interval a
jsgt Bottom _ = Bottom
jsgt _ Bottom = Bottom
jsgt (Interval min1 max1) (Interval min2 max2)
  | newMin > max1 = Bottom
  | otherwise      = Interval newMin max1
  where newMin = max min1 (min2 + 1)

jsge :: (Ord a, Bounded a, Num a) => Interval a -> Interval a -> Interval a
jsge Bottom _ = Bottom
jsge _ Bottom = Bottom
jsge (Interval min1 max1) (Interval min2 max2)
  | newMin > max1 = Bottom
  | otherwise      = Interval newMin max1
  where newMin = max min1 min2

jslt :: (Ord a, Bounded a, Num a) => Interval a -> Interval a -> Interval a
jslt Bottom _ = Bottom
jslt _ Bottom = Bottom
jslt (Interval min1 max1) (Interval min2 max2)
  | min1 > newMax = Bottom
  | otherwise      = Interval min1 newMax
  where newMax = min max1 (max2 - 1)

jsle :: (Ord a, Bounded a, Num a) => Interval a -> Interval a -> Interval a
jsle Bottom _ = Bottom
jsle _ Bottom = Bottom
jsle (Interval min1 max1) (Interval min2 max2)
  | min1 > newMax = Bottom
  | otherwise      = Interval min1 newMax
  where newMax = min max1 max2
