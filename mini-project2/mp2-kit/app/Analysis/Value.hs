module Analysis.Value
  ( Base(..)
  , Value(..)
  , top
  , constant
  , range
  , norm
  , asWords
  , fromWords
  , addition
  , subtraction
  , multiplication
  , division
  , modulo
  , lsh
  , rsh
  , arsh
  , bitAnd
  , bitOr
  , bitXor
  , inRegion
  , inGuardZone
  , showValue
  )
where

import Data.Bits (shiftR)

import Analysis.Bound
import Analysis.Lattice

-- | What a value is relative to.
data Base
  = Num   -- ^ a number (base 0)
  | DB    -- ^ a pointer relative to DB, the start of the data region
  deriving (Eq, Show)

data Value
  = Bottom
  | Value Base Bound Bound
  deriving (Eq, Show)

-- | Any word.
top :: Value
top = Value Num (constB 0) (constB (two32 - 1))

instance Lattice Value where
  bottom = Bottom

  -- the union of the intervals; values with different bases have nothing
  -- in common but "any word"
  join Bottom y = y
  join x Bottom = x
  join (Value b lo hi) (Value b' lo' hi')
    | b /= b' = top
    | otherwise = norm (Value b (lowerOf lo lo') (upperOf hi hi'))
    where
      -- when neither bound is below the other for every size, fall back
      -- to a number that is below (above) both for every size
      lowerOf x y
        | leqB x y = x
        | leqB y x = y
        | otherwise = constB (min (minB x) (minB y))
      upperOf x y
        | leqB y x = x
        | leqB x y = y
        | otherwise = constB (max (maxB x) (maxB y))

  -- a sufficient check: same base and the interval inside the other one
  -- (every value is below top)
  leq Bottom _ = True
  leq _ Bottom = False
  leq _ y | y == top = True
  leq (Value b lo hi) (Value b' lo' hi') =
    b == b' && leqB lo' lo && leqB hi hi'

-- | The word k.
constant :: Integer -> Value
constant k = norm (Value Num (constB k) (constB k))

-- | The words l .. h.
range :: Integer -> Integer -> Value
range l h = norm (Value Num (constB l) (constB h))

-- | A canonical representative.  An interval that spans 2^32 or more
-- integers stands for every word; any other interval is shifted by a
-- multiple of 2^32 so that its smallest value lies in [-2^31, 2^31) (so
-- that the immediate 0xffffffc0 added to a pointer counts as -64).
norm :: Value -> Value
norm Bottom = Bottom
norm (Value b lo hi)
  | maxB (hi `minusB` lo) >= two32 - 1 = top
  | otherwise = Value b (shift lo) (shift hi)
  where
    n = (minB lo + (two32 `div` 2)) `div` two32
    shift x = x `minusB` constB (n * two32)

-- | The words [l, h], 0 <= l <= h < 2^32, that a number stands for, if
-- a shift by a multiple of 2^32 puts all its representatives into
-- [0, 2^32).  Nothing for pointers and for numbers that wrap around.
asRange :: Value -> Maybe (Integer, Integer)
asRange (Value Num lo hi) =
  let n = minB lo `div` two32
      l = minB lo - (n * two32)
      h = maxB hi - (n * two32)
  in if h < two32 then Just (l, h) else Nothing
asRange _ = Nothing

-- | Like 'asRange', but every value is some word.
wordRange :: Value -> (Integer, Integer)
wordRange v = maybe (0, two32 - 1) id (asRange v)

-- | The word of a value that stands for exactly one word.
single :: Value -> Maybe Integer
single v =
  case asRange v of
    Just (l, h) | l == h -> Just l
    _ -> Nothing

-- | Like 'asRange', but the bounds may still mention SIZE (for the
-- comparisons, which need i < SIZE after comparing with r2).
asWords :: Value -> Maybe (Bound, Bound)
asWords (Value Num lo hi) =
  let s = constB ((minB lo `div` two32) * two32)
      lo' = lo `minusB` s
      hi' = hi `minusB` s
  in if maxB hi' < two32 then Just (lo', hi') else Nothing
asWords _ = Nothing

-- | The inverse of 'asWords'.
fromWords :: (Bound, Bound) -> Value
fromWords (l, h) = norm (Value Num l h)

------------------------------------------------------------------------
-- Operators (Table 2).  Bottom in, Bottom out.

-- | Apply an operator to two values that are not Bottom.
strict :: (Value -> Value -> Value) -> Value -> Value -> Value
strict _ Bottom _ = Bottom
strict _ _ Bottom = Bottom
strict f x y = norm (f x y)

-- | A pointer plus a number is a pointer; two pointers mean nothing.
addition :: Value -> Value -> Value
addition = strict add
  where
    add (Value b lo hi) (Value b' lo' hi') =
      case (b, b') of
        (Num, Num) -> Value Num (lo `plusB` lo') (hi `plusB` hi')
        (DB, Num) -> Value DB (lo `plusB` lo') (hi `plusB` hi')
        (Num, DB) -> Value DB (lo `plusB` lo') (hi `plusB` hi')
        (DB, DB) -> top
    add _ _ = Bottom

-- | The difference of two pointers is a number (the DBs cancel).
subtraction :: Value -> Value -> Value
subtraction = strict sub
  where
    sub (Value b lo hi) (Value b' lo' hi') =
      case (b, b') of
        (Num, Num) -> Value Num (lo `minusB` hi') (hi `minusB` lo')
        (DB, Num) -> Value DB (lo `minusB` hi') (hi `minusB` lo')
        (DB, DB) -> Value Num (lo `minusB` hi') (hi `minusB` lo')
        (Num, DB) -> top
    sub _ _ = Bottom

-- | Precise when one factor is a known word.
multiplication :: Value -> Value -> Value
multiplication = strict mul
  where
    mul x y =
      case (single x, single y) of
        (_, Just c) -> scale c x
        (Just c, _) -> scale c y
        _ ->
          case (asRange x, asRange y) of
            (Just (l, h), Just (l', h')) -> range (l * l') (h * h')
            _ -> top

-- | Multiplication by the word c, taken as the integer closest to 0.
scale :: Integer -> Value -> Value
scale _ Bottom = Bottom
scale c (Value b lo hi)
  | c' == 0 = constant 0
  | c' == 1 = Value b lo hi
  | b == DB = top
  | c' > 0 = Value Num (scaleB c' lo) (scaleB c' hi)
  | otherwise = Value Num (scaleB c' hi) (scaleB c' lo)
  where
    c' = if c >= two32 `div` 2 then c - two32 else c

-- | Unsigned; division by 0 gives 0.
division :: Value -> Value -> Value
division = strict (\x y ->
  let (l, h) = wordRange x
      (l', h') = wordRange y
  in if l' > 0 then range (l `div` h') (h `div` l') else range 0 h)

-- | Unsigned; modulo 0 gives the dividend.
modulo :: Value -> Value -> Value
modulo = strict (\x y ->
  let (l, h) = wordRange x
      (l', h') = wordRange y
  in if l' > 0 && h < l' then range l h        -- x < y: x mod y = x
     else if l' > 0 then range 0 (min h (h' - 1))
     else range 0 h)                            -- y may be 0: x mod 0 = x

-- | x << s is x * 2^s modulo 2^32, if the shift s is known.
lsh :: Value -> Value -> Value
lsh = strict (\x y -> maybe top (\s -> multiplication x (constant (2 ^ (s `mod` 32)))) (single y))

rsh :: Value -> Value -> Value
rsh = strict (\x y ->
  let (l, h) = wordRange x
  in case single y of
       Just s -> range (l `shiftR` amount s) (h `shiftR` amount s)
       Nothing -> range 0 h)

-- | A non-negative number shifts like rsh.
arsh :: Value -> Value -> Value
arsh = strict (\x y ->
  let (l, h) = wordRange x
  in case single y of
       Just s | h < two32 `div` 2 -> range (l `shiftR` amount s) (h `shiftR` amount s)
       _ -> top)

-- | The shift amount: micro-eBPF uses y mod 32.
amount :: Integer -> Int
amount s = fromInteger (s `mod` 32)

bitAnd, bitOr, bitXor :: Value -> Value -> Value
bitAnd = strict (\x y -> range 0 (min (snd (wordRange x)) (snd (wordRange y))))
bitOr = strict (\x y ->
  let (l, h) = wordRange x
      (l', h') = wordRange y
  in range (max l l') (ones (max h h')))
bitXor = strict (\x y -> range 0 (ones (max (snd (wordRange x)) (snd (wordRange y)))))

-- | The smallest 2^j - 1 >= v: an upper bound of v or w and v xor w.
ones :: Integer -> Integer
ones v = until (>= v) (\m -> (2 * m) + 1) 0

inRegion :: Value -> Integer -> Bool
inRegion (Value DB lo hi) o =
  leqB (constB 0) (lo `plusB` constB o)
    && leqB (hi `plusB` constB o) (sizeB `minusB` constB 1)
inRegion _ _ = False

inGuardZone :: Value -> Integer -> Bool
inGuardZone (Value DB lo hi) o =
  leqB (constB (-2^15)) (lo `plusB` constB o)
    && leqB (hi `plusB` constB o) ((sizeB `minusB` constB 1) `plusB` constB (2^15))
inGuardZone _ _ = False

-- FOR GUARD ZONE EXTENSION
-- | Does the address lie within the guard zones? (With wrapping)
-- inGuardZone :: Region -> Word32 -> Bool
-- inGuardZone r x = (x - (rBase r - guardZoneSize)) < ((rLimit r - rBase r) + (2 * guardZoneSize))

showValue :: Value -> String
showValue Bottom = "Bottom"
showValue v@(Value b lo hi)
  | v == top = "any word"
  | otherwise = (if b == DB then "DB + " else "") ++ interval
  where
    interval
      | lo == hi = "[" ++ showB lo ++ "]"
      | otherwise = "[" ++ showB lo ++ ", " ++ showB hi ++ "]"
