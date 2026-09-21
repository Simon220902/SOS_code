-- Jump-comparison narrowing operators: given the intervals of the two operands compared by a
-- JCond, each of these computes the narrowed intervals for *both* operands assuming the
-- comparison held -- (narrowedLhs, narrowedRhs). Used directly by Ebpf.EvaluateTransition's
-- Assert handling, which used to get the rhs narrowing via a second call with a flipped
-- comparison (e.g. "dst > src" also narrows src via "src < dst"); that's now folded into each
-- operator itself so both sides come from a single, consistent evaluation of the same operand
-- bounds.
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

jeq :: (Ord a, Bounded a) => Interval a -> Interval a -> (Interval a, Interval a)
jeq Bottom _ = (Bottom, Bottom)
jeq _ Bottom = (Bottom, Bottom)
jeq (Interval min1 max1) (Interval min2 max2)
  | max1 < min2 = (Bottom, Bottom) -- non-overlapping ranges
  | max2 < min1 = (Bottom, Bottom) -- non-overlapping ranges
  | otherwise   = (isect, isect)   -- dst == src, so both narrow to their intersection
  where isect = Interval (max min1 min2) (min max1 max2)

-- unsigned
jgt :: (Ord a, Bounded a, Num a) => Interval a -> Interval a -> (Interval a, Interval a)
jgt Bottom _ = (Bottom, Bottom)
jgt _ Bottom = (Bottom, Bottom)
jgt (Interval min1 max1) (Interval min2 max2)
  | min1 >= 0 && min2 >= 0 = jsgt (Interval min1 max1) (Interval min2 max2) -- if they're both positive we can use the signed version
  | otherwise               = (top, top)                                    -- otherwise (one or both ranges are partially or fully negative), it's difficult to infer anything
  where top = Interval minBound maxBound

-- unsigned
jge :: (Ord a, Bounded a, Num a) => Interval a -> Interval a -> (Interval a, Interval a)
jge Bottom _ = (Bottom, Bottom)
jge _ Bottom = (Bottom, Bottom)
jge (Interval min1 max1) (Interval min2 max2)
  | min1 >= 0 && min2 >= 0 = jsge (Interval min1 max1) (Interval min2 max2)
  | otherwise               = (top, top)
  where top = Interval minBound maxBound

-- unsigned
jlt :: (Ord a, Bounded a, Num a) => Interval a -> Interval a -> (Interval a, Interval a)
jlt Bottom _ = (Bottom, Bottom)
jlt _ Bottom = (Bottom, Bottom)
jlt (Interval min1 max1) (Interval min2 max2)
  | min1 >= 0 && min2 >= 0 = jslt (Interval min1 max1) (Interval min2 max2)
  | otherwise               = (top, top)
  where top = Interval minBound maxBound

-- unsigned
jle :: (Ord a, Bounded a, Num a) => Interval a -> Interval a -> (Interval a, Interval a)
jle Bottom _ = (Bottom, Bottom)
jle _ Bottom = (Bottom, Bottom)
jle (Interval min1 max1) (Interval min2 max2)
  | min1 >= 0 && min2 >= 0 = jsle (Interval min1 max1) (Interval min2 max2)
  | otherwise               = (top, top)
  where top = Interval minBound maxBound

-- bitwise and? -- neither side gains any information from this
jset :: (Ord a, Bounded a) => Interval a -> Interval a -> (Interval a, Interval a)
jset Bottom _ = (Bottom, Bottom)
jset _ Bottom = (Bottom, Bottom)
jset i1 i2   = (i1, i2)

jne :: (Ord a, Bounded a, Num a) => Interval a -> Interval a -> (Interval a, Interval a)
jne Bottom _ = (Bottom, Bottom)
jne _ Bottom = (Bottom, Bottom)
jne (Interval min1 max1) (Interval min2 max2)
  | min1 == max1 && min2 == max2 && min1 == min2 = (Bottom, Bottom) -- if the values are equal they cannot be not equal
  | otherwise                                     = (narrowedLhs, narrowedRhs)
  where
    narrowedLhs
      | min2 == max2 && min1 == min2 = Interval (min1 + 1) max1 -- e.g. [2,4] != [2,2] -> [3,4]
      | min2 == max2 && max1 == min2 = Interval min1 (max1 - 1) -- e.g. [2,4] != [4,4] -> [2,3]
      | otherwise                     = Interval min1 max1       -- no info gained
    narrowedRhs
      | min1 == max1 && min2 == min1 = Interval (min2 + 1) max2 -- mirror of narrowedLhs, dst and src swapped
      | min1 == max1 && max2 == min1 = Interval min2 (max2 - 1)
      | otherwise                     = Interval min2 max2

-- each of these four narrows both operands down to the values that could satisfy the
-- comparison; when NO pair of values could possibly satisfy it (e.g. interval1 is entirely
-- below interval2 for jsgt), the narrowed bound overshoots past the other bound instead of
-- landing inside it, which built an inverted (lo > hi) interval rather than the correct Bottom
-- (no valid narrowing / this branch is unreachable) -- both sides independently detect the same
-- unsatisfiability and both come back Bottom.
jsgt :: (Ord a, Bounded a, Num a) => Interval a -> Interval a -> (Interval a, Interval a)
jsgt Bottom _ = (Bottom, Bottom)
jsgt _ Bottom = (Bottom, Bottom)
jsgt (Interval min1 max1) (Interval min2 max2) = (narrowedLhs, narrowedRhs)
  where
    newMin1 = max min1 (min2 + 1)
    narrowedLhs = if newMin1 > max1 then Bottom else Interval newMin1 max1
    newMax2 = min max2 (max1 - 1) -- src < dst
    narrowedRhs = if min2 > newMax2 then Bottom else Interval min2 newMax2

jsge :: (Ord a, Bounded a, Num a) => Interval a -> Interval a -> (Interval a, Interval a)
jsge Bottom _ = (Bottom, Bottom)
jsge _ Bottom = (Bottom, Bottom)
jsge (Interval min1 max1) (Interval min2 max2) = (narrowedLhs, narrowedRhs)
  where
    newMin1 = max min1 min2
    narrowedLhs = if newMin1 > max1 then Bottom else Interval newMin1 max1
    newMax2 = min max2 max1 -- src <= dst
    narrowedRhs = if min2 > newMax2 then Bottom else Interval min2 newMax2

jslt :: (Ord a, Bounded a, Num a) => Interval a -> Interval a -> (Interval a, Interval a)
jslt Bottom _ = (Bottom, Bottom)
jslt _ Bottom = (Bottom, Bottom)
jslt (Interval min1 max1) (Interval min2 max2) = (narrowedLhs, narrowedRhs)
  where
    newMax1 = min max1 (max2 - 1)
    narrowedLhs = if min1 > newMax1 then Bottom else Interval min1 newMax1
    newMin2 = max min2 (min1 + 1) -- src > dst
    narrowedRhs = if newMin2 > max2 then Bottom else Interval newMin2 max2

jsle :: (Ord a, Bounded a, Num a) => Interval a -> Interval a -> (Interval a, Interval a)
jsle Bottom _ = (Bottom, Bottom)
jsle _ Bottom = (Bottom, Bottom)
jsle (Interval min1 max1) (Interval min2 max2) = (narrowedLhs, narrowedRhs)
  where
    newMax1 = min max1 max2
    narrowedLhs = if min1 > newMax1 then Bottom else Interval min1 newMax1
    newMin2 = max min2 min1 -- src >= dst
    narrowedRhs = if newMin2 > max2 then Bottom else Interval newMin2 max2
