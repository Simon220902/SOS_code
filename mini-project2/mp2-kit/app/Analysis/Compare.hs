module Analysis.Compare
  ( jeq
  , jne
  , jgt
  , jge
  , jlt
  , jle
  , jsgt
  , jsge
  , jslt
  , jsle
  , jset
  )
where

import Analysis.Bound
import Analysis.Value

-- unsigned
jlt :: Value -> Value -> (Value, Value)
jlt Bottom _ = (Bottom, Bottom)
jlt _ Bottom = (Bottom, Bottom)
jlt dst src =
  case (asWords dst, asWords src) of
    (Just (min1, max1), Just (min2, max2)) ->
      let newMax1 = tighterMax max1 (minus1 max2)  -- dst < src <= max2
          newMin2 = tighterMin min2 (plus1 min1)   -- src > dst >= min1
      in narrowed (min1, newMax1) (newMin2, max2)
    _ -> (dst, src)

-- unsigned
jle :: Value -> Value -> (Value, Value)
jle Bottom _ = (Bottom, Bottom)
jle _ Bottom = (Bottom, Bottom)
jle dst src =
  case (asWords dst, asWords src) of
    (Just (min1, max1), Just (min2, max2)) ->
      let newMax1 = tighterMax max1 max2           -- dst <= src <= max2
          newMin2 = tighterMin min2 min1           -- src >= dst >= min1
      in narrowed (min1, newMax1) (newMin2, max2)
    _ -> (dst, src)

-- unsigned
jgt :: Value -> Value -> (Value, Value)
jgt Bottom _ = (Bottom, Bottom)
jgt _ Bottom = (Bottom, Bottom)
jgt dst src =
  case (asWords dst, asWords src) of
    (Just (min1, max1), Just (min2, max2)) ->
      let newMin1 = tighterMin min1 (plus1 min2)   -- dst > src >= min2
          newMax2 = tighterMax max2 (minus1 max1)  -- src < dst <= max1
      in narrowed (newMin1, max1) (min2, newMax2)
    _ -> (dst, src)

-- unsigned
jge :: Value -> Value -> (Value, Value)
jge Bottom _ = (Bottom, Bottom)
jge _ Bottom = (Bottom, Bottom)
jge dst src =
  case (asWords dst, asWords src) of
    (Just (min1, max1), Just (min2, max2)) ->
      let newMin1 = tighterMin min1 min2           -- dst >= src >= min2
          newMax2 = tighterMax max2 max1           -- src <= dst <= max1
      in narrowed (newMin1, max1) (min2, newMax2)
    _ -> (dst, src)

-- ** Equality **

jeq :: Value -> Value -> (Value, Value)
jeq Bottom _ = (Bottom, Bottom)
jeq _ Bottom = (Bottom, Bottom)
jeq dst src =
  case (asWords dst, asWords src) of
    (Just (min1, max1), Just (min2, max2)) ->
      -- dst == src, so both narrow to their intersection
      let isect = (tighterMin min1 min2, tighterMax max1 max2)
      in narrowed isect isect
    _ -> (dst, src)

jne :: Value -> Value -> (Value, Value)
jne Bottom _ = (Bottom, Bottom)
jne _ Bottom = (Bottom, Bottom)
jne dst src =
  case (asWords dst, asWords src) of
    (Just (min1, max1), Just (min2, max2)) ->
      let narrowedLhs
            | min2 == max2 && min1 == min2 = (plus1 min1, max1)   -- e.g. [2,4] != [2,2] -> [3,4]
            | min2 == max2 && max1 == min2 = (min1, minus1 max1)  -- e.g. [2,4] != [4,4] -> [2,3]
            | otherwise                    = (min1, max1)         -- no info gained
          narrowedRhs
            | min1 == max1 && min2 == min1 = (plus1 min2, max2)   -- mirror of narrowedLhs
            | min1 == max1 && max2 == min1 = (min2, minus1 max2)
            | otherwise                    = (min2, max2)
      in narrowed narrowedLhs narrowedRhs
    _ -> (dst, src)

-- ** Signed comparisons **

-- signed: the unsigned comparison if both are words below 2^31, otherwise no info gained
jslt :: Value -> Value -> (Value, Value)
jslt Bottom _ = (Bottom, Bottom)
jslt _ Bottom = (Bottom, Bottom)
jslt dst src
  | nonNegative dst && nonNegative src = jlt dst src
  | otherwise                          = (dst, src)

-- signed
jsle :: Value -> Value -> (Value, Value)
jsle Bottom _ = (Bottom, Bottom)
jsle _ Bottom = (Bottom, Bottom)
jsle dst src
  | nonNegative dst && nonNegative src = jle dst src
  | otherwise                          = (dst, src)

-- signed
jsgt :: Value -> Value -> (Value, Value)
jsgt Bottom _ = (Bottom, Bottom)
jsgt _ Bottom = (Bottom, Bottom)
jsgt dst src
  | nonNegative dst && nonNegative src = jgt dst src
  | otherwise                          = (dst, src)

-- signed
jsge :: Value -> Value -> (Value, Value)
jsge Bottom _ = (Bottom, Bottom)
jsge _ Bottom = (Bottom, Bottom)
jsge dst src
  | nonNegative dst && nonNegative src = jge dst src
  | otherwise                          = (dst, src)

-- ** jset **

-- dst and src have a common 1 bit: intervals cannot express that, so no info gained
jset :: Value -> Value -> (Value, Value)
jset dst src = (dst, src)

-- ** Helpers **
tighterMax :: Bound -> Bound -> Bound
tighterMax old candidate = if leqB candidate old then candidate else old

tighterMin :: Bound -> Bound -> Bound
tighterMin old candidate = if leqB old candidate then candidate else old

plus1, minus1 :: Bound -> Bound
plus1 b = b `plusB` constB 1
minus1 b = b `minusB` constB 1

nonNegative :: Value -> Bool
nonNegative v =
  case asWords v of
    Just (_, max1) -> maxB max1 < two32 `div` 2
    Nothing        -> False

-- | The narrowed ranges as values, or (Bottom, Bottom) if one of them is
-- empty (min > max for every size): the comparison can never hold.
narrowed :: (Bound, Bound) -> (Bound, Bound) -> (Value, Value)
narrowed (min1, max1) (min2, max2)
  | empty min1 max1 || empty min2 max2 = (Bottom, Bottom)
  | otherwise                          = (fromWords (min1, max1), fromWords (min2, max2))
  where
    empty lo hi = leqB (plus1 hi) lo
