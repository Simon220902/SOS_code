module Analysis.Bound
  ( Bound(..)
  , two32
  , sizeMin
  , sizeMax
  , constB
  , sizeB
  , plusB
  , minusB
  , scaleB
  , minB
  , maxB
  , leqB
  , showB
  )
where

two32 :: Integer
two32 = 2 ^ (32 :: Int)

-- | The admissible sizes of the data region (D1-D3).
sizeMin, sizeMax :: Integer
sizeMin = 512
sizeMax = two32 - 4

-- | The bound k*SIZE + c.
data Bound = Bound !Integer !Integer
  deriving (Eq, Show)

-- | The number c.
constB :: Integer -> Bound
constB = Bound 0

-- | SIZE itself.
sizeB :: Bound
sizeB = Bound 1 0

plusB, minusB :: Bound -> Bound -> Bound
plusB (Bound k c) (Bound k' c') = Bound (k + k') (c + c')
minusB (Bound k c) (Bound k' c') = Bound (k - k') (c - c')

scaleB :: Integer -> Bound -> Bound
scaleB n (Bound k c) = Bound (n * k) (n * c)

-- | The smallest and the largest value of a bound over all admissible
-- sizes; a linear function takes them at the ends of [sizeMin, sizeMax].
minB, maxB :: Bound -> Integer
minB (Bound k c) = min (k * sizeMin) (k * sizeMax) + c
maxB (Bound k c) = max (k * sizeMin) (k * sizeMax) + c

-- | b <= b' for every admissible size.  Only a partial order: neither
-- 600 <= SIZE - 1 nor SIZE - 1 <= 600 holds for every size.
leqB :: Bound -> Bound -> Bool
leqB b b' = maxB (b `minusB` b') <= 0

-- | A bound as text: 64, SIZE, SIZE-4, 2*SIZE+1, ...
showB :: Bound -> String
showB (Bound 0 c) = show c
showB (Bound k c) = coefficient ++ "SIZE" ++ constant
  where
    coefficient
      | k == 1 = ""
      | k == -1 = "-"
      | otherwise = show k ++ "*"
    constant
      | c == 0 = ""
      | c > 0 = '+' : show c
      | otherwise = show c
