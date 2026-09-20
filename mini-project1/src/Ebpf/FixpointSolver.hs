module Ebpf.FixpointSolver
(
  solve
)
where

import Data.Int (Int64, Int8)
import Data.Map (Map, empty, insert, insertWith, fromList, findWithDefault)
import Data.Bits

import Ebpf.Asm
import Ebpf.Cfg (CFG, Label, Trans)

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
type Transitions = Map Label [(Trans, Label)]

class Lattice a where
  bottom :: a
  join :: a -> a -> a    -- ⊔, merge predecessors
  leq :: a -> a -> Bool -- ⊑, fixpoint termination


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


newtype BitValues
  = BitValues [(Bool, Bool)]
  deriving (Eq, Show)

instance Lattice BitValues where
  bottom = BitValues []

  join x y = BitValues $ zip newIs1Bits newUnknownBits
    where
      newIs1Bits = map (uncurry (&&)) $ zip (is1 x) (is1 y)
      newUnknownBits =
        let is1BitsDisagree = map (\ (a, b) -> not $ (a && b) || (not a && not b)) $ zip (is1 x) (is1 y)
        in map (uncurry (||)) $ zip is1BitsDisagree $ map (uncurry (||)) $ zip (isUnknown x) (isUnknown y)

  leq x y = join x y == y

data State =
  State
    { regs :: Map Reg (Interval64)
    , mem  :: Map Int BitValues   -- 0 .. 511
    -- TODO mem should use 8bit bitmask
    }
  deriving (Eq, Show) 


generateTransitions :: CFG -> Transitions
generateTransitions cfg =
  foldl (\ transitions (fromLabel, trans, toLabel) ->
    insertWith (++) toLabel [(trans, fromLabel)] transitions
  ) empty cfg

emptyState :: State
emptyState = State
  {
    regs = fromList [(Reg i, Bottom) | i <- [0..10]]
  , mem = fromList [(i, BitValues []) | i <- [0..511]] -- TODO: What is the bottom value?
  }

lookup' :: Label -> Map Label State -> State
lookup' = findWithDefault emptyState

_initstate :: [Label] -> Map Label State
_initstate labels =
  fromList (map (\l -> (l, emptyState)) labels)

solve :: [Label] -> CFG -> Map Label State
solve labels cfg =
  let states = undefined -- initstate([Label]) :: Map Label State
      transitions = generateTransitions cfg
  in solveHelper labels transitions states

choose :: [Label] -> (Label, [Label])
choose [] = undefined -- shouldn't happen
choose (elm:rest) = (elm, rest)

solveHelper :: [Label] -> Transitions -> Map Label State -> Map Label State
solveHelper [] _ states = states
solveHelper labels transitions states =
  let (label, labels') = choose labels -- TODO if we don't end up making better choose functions, this should be inlined in this equation's pattern
      newState = step (findWithDefault [] label transitions) (lookup' label states)
      states' = insert label newState states -- states joined with newState
      labels'' = if (lookup' label states) == newState then labels' else label : labels' -- TODO and add all dependents
  in solveHelper labels'' transitions states'

bigUnion :: [State] -> State
bigUnion = undefined

step :: [(Trans, Label)] -> State -> State
step _transitions _state = 
  let evaluations = undefined -- map (evaluateTransition state) transitions
  in bigUnion evaluations


{-
Correctness Observations:
- R10 is a frame-pointer pointing to the end of the frame. (and per: https://docs.kernel.org/6.3/bpf/instruction-set.html#id3 it cannot ever be overwritten...)
- Wrt. call there is a choice on whether we want to trust the external function to adhere to the eBPF calling-convention (maybe we should make this an option within our analysis)
-}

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

is1 :: BitValues -> [Bool]
is1 (BitValues bvals) = map fst bvals

isUnknown :: BitValues -> [Bool]
isUnknown (BitValues bvals) = map snd bvals

interval64ToBitValues :: Interval64 -> BitValues
interval64ToBitValues Bottom = BitValues [] -- TODO Figure out what is the bottom for BitValues and or how to handle errors in general across these functions
interval64ToBitValues (Interval lowerBound upperBound) =
  if (isLowerNeg && isUpperNeg || (not isLowerNeg && not isUpperNeg))
  then
    let lowerBoundBits = bitsOf lowerBound
        upperBoundBits = bitsOf upperBound
        unknownBits =
          scanl (\ acc  bit -> acc || bit) True $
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
      bitsOf x = reverse [(x `div` 2^i) `mod` 2 | i <- [(0 :: Int64) .. 63]]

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
    
    bitsToInteger :: [Integer] -> Integer
    bitsToInteger bits = snd $ foldr (\ bit (i, s) -> (i + 1, s + bit * 2^i)) (0 :: Integer, 0) bits
    lowerBound =
      -2^numbits * (boolToInteger $ is1MostSig || isUnknownMostSig) + bitsToInteger lowerBoundRestBits
      where
        lowerBoundRestBits = map boolToInteger (map fst rest)
    upperbound =
      -2^numbits * (boolToInteger is1MostSig) + bitsToInteger upperBoundRestBits
      where
        upperBoundRestBits = map boolToInteger (map (uncurry (||)) rest)

-- TODO I think this might result in bad intervals in case of overflow..
addition :: (Ord a, Bounded a, Num a) => Interval a -> Interval a -> Interval a
addition Bottom y = y
addition x Bottom = x
addition (Interval min1 max1) (Interval min2 max2) = 
  Interval (min1+min2) (max1+max2)

subtraction :: (Ord a, Bounded a, Num a) => Interval a -> Interval a -> Interval a
subtraction Bottom (Interval a b) =  Interval (-b) (-a)
subtraction x Bottom = x
subtraction (Interval min1 max1) (Interval min2 max2) = 
  Interval (min1-max2) (max1-min2)

multiplication :: (Ord a, Bounded a, Num a) => Interval a -> Interval a -> Interval a
multiplication Bottom _ = Bottom
multiplication _ Bottom = Bottom
multiplication (Interval min1 max1) (Interval min2 max2) =
  Interval (minimum products) (maximum products)
  where products = [min1*min2, min1*max2, max1*min2, max1*max2]

division :: (Ord a, Bounded a, Integral a) => Interval a -> Interval a -> Interval a
division Bottom _ = Bottom
division _ Bottom = Bottom
division (Interval min1 max1) (Interval min2 max2)
  | min2 <= 0 && 0 <= max2 = Interval minBound maxBound -- divisor range includes 0, division undefined there; overestimate
  | otherwise               = Interval (minimum quotients) (maximum quotients)
  where quotients = [min1 `div` min2, min1 `div` max2, max1 `div` min2, max1 `div` max2]

and :: BitValues -> BitValues -> BitValues
and (BitValues bits1) (BitValues bits2) =
  let isOnes = map (\(a, b) -> a && b) $ zip isOnes1 isOnes2
      unknown = map (\(a, b) -> a || b) $ zip unknown1 unknown2
  in BitValues $ zip isOnes unknown
  where
    (isOnes1, unknown1) = unzip bits1
    (isOnes2, unknown2) = unzip bits2

or :: BitValues -> BitValues -> BitValues
or (BitValues bits1) (BitValues bits2) =
  let isOnes = map (\(a, b) -> a || b) $ zip isOnes1 isOnes2
      unknown = map (\(a, (b, isOne)) -> (a || b) && (not isOne)) $ zip unknown1 $ zip unknown2 isOnes
  in BitValues $ zip isOnes unknown
  where
    (isOnes1, unknown1) = unzip bits1
    (isOnes2, unknown2) = unzip bits2

xor :: BitValues -> BitValues -> BitValues
xor (BitValues bits1) (BitValues bits2) =
  let isOnes = map (\((isOne1, isZero1), (isOne2, isZero2)) -> isOne1 && isZero2 || isOne2 && isZero1) $ zip (zip isOnes1 isZero1) (zip isOnes2 isZero2)
      unknown = map (\(a, b) -> a || b) $ zip unknown1 unknown2
  in BitValues $ zip isOnes unknown
  where
    (isOnes1, unknown1) = unzip bits1
    (isOnes2, unknown2) = unzip bits2
    isZero1 = map (\(isOne, unknown) -> not isOne && not unknown) $ zip isOnes1 unknown1
    isZero2 = map (\(isOne, unknown) -> not isOne && not unknown) $ zip isOnes2 unknown2


modulo :: (Ord a, Bounded a, Num a) => Interval a -> Interval a -> Interval a
modulo Bottom _ = Bottom
modulo _ Bottom = Bottom
modulo (Interval min1 max1) (Interval  min2 max2)
  | max2 < 0                       = modulo (Interval min1 max1) (Interval (abs max2) (abs min2)) -- divisor fully negative: magnitudes flip order
  | min2 < 0                       = modulo (Interval min1 max1) (Interval 0 (max (abs min2) (abs max2))) -- divisor straddles zero
  | min1 < 0 || max1 < 0           = Interval minBound maxBound -- this case is finnicky, so we're overestimating for now. TODO
  | abs max1 < min2                = Interval min1 max1
  | abs max1 < max2                = Interval 0 max1
  | otherwise                  = Interval 0 (max2-1)

-- Simon question: Why are we doing this on intervals and not bit-intervals? Do we know it will be okay?
lsh :: (Ord a, Bounded a, Integral a) => Interval a -> a -> Interval a
lsh Bottom _ = Bottom
lsh (Interval a b) i =
  Interval (a * 2^i) (b * 2^i)

arsh :: (Ord a, Bounded a, Integral a) => Interval a -> a -> Interval a
arsh Bottom _ = Bottom
arsh (Interval a b) 0 = Interval a b
arsh (Interval a b) i = Interval ((a `mod` 2^(i-1)) `div` (2^i)) ((b `mod` 2^(i-1)) `div` (2^i))

-- the ebpf docs say the sign bit on a2 and b2 are masked out, so this is sound.
rsh :: (Ord a, Bounded a, Integral a, Bits a) => Interval a -> Interval a -> Interval a
rsh Bottom _ = Bottom
rsh _ Bottom = Bottom
rsh (Interval min1 max1) (Interval min2 max2)
  | min2 < 0 && max2 < 0            = rsh (Interval min1 max1) (Interval (max2 .&. maxBound) (min2 .&. maxBound)) -- if shift range is negative, apply mask to both and get a new range
  | min2 < 0                        = rsh (Interval min1 max1) (Interval 0 maxBound) -- if shift range is partly negative and passes 0, it can be any positive value after masking
  | min1 >= 0 && max1 >= 0          = Interval (shiftRL min1 max2) (shiftRL max1 min2)
  | min1 < 0 && max1 < 0            = Interval (shiftRL max1 min2) (shiftRL min1 max2) -- the smaller number will always become the larger number when shifting negative numbers.
  | otherwise {- min1<0, max1>=0 -} = Interval 0 maxBound -- since the range goes through 0 and is partially negative, the result after shift can have any positive value.

-- logical right shift helper, can't get types working correctly
shiftRL a b
    | b == 0    = a
    | a >= 0    = a `div` 2^(mask b)
    | b == 1    = mask (a `div` 2)
    | otherwise = (mask (a `div` 2)) `div` 2^(mask (b-1))
  where
    mask c = if c >= 0 then c else (c + maxBound + 1) -- equivalent to masking out the sign bit as per ebpf docs


----- jump comparisons ------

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

jsgt :: (Ord a, Bounded a, Num a) => Interval a -> Interval a -> Interval a
jsgt Bottom _ = Bottom
jsgt _ Bottom = Bottom
jsgt (Interval min1 max1) (Interval min2 max2) =
  Interval (max min1 (min2 + 1)) max1

jsge :: (Ord a, Bounded a, Num a) => Interval a -> Interval a -> Interval a
jsge Bottom _ = Bottom
jsge _ Bottom = Bottom
jsge (Interval min1 max1) (Interval min2 max2) =
  Interval (max min1 min2) max1

jslt :: (Ord a, Bounded a, Num a) => Interval a -> Interval a -> Interval a
jslt Bottom _ = Bottom
jslt _ Bottom = Bottom
jslt (Interval min1 max1) (Interval min2 max2) =
  Interval min1 (min max1 (max2 - 1))

jsle :: (Ord a, Bounded a, Num a) => Interval a -> Interval a -> Interval a
jsle Bottom _ = Bottom
jsle _ Bottom = Bottom
jsle (Interval min1 max1) (Interval min2 max2) =
  Interval min1 (min max1 max2)


-- unary negation
neg :: (Ord a, Bounded a, Num a) => Interval a -> Interval a
neg Bottom = Bottom
neg (Interval min1 max1) = Interval (-max1) (-min1)

-- to little endian, we basically lose all info
le :: Interval64 -> Interval64
le Bottom = Bottom
le i = maybe Bottom id $ bitValuesToInterval64 $ changeEndianess B64 $ interval64ToBitValues i

-- to big endian, we basically lose all info
be :: Interval64 -> Interval64
be Bottom = Bottom
be i = maybe Bottom id $ bitValuesToInterval64 $ changeEndianess B64 $ interval64ToBitValues i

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

------------------------------------------------------------------------------------------------------------------------

{-
evaluateTransition :: State -> Trans -> Label -> State
evaluateTransition s Unconditional _ = s
evaluateTransition s (NonCF i) l = case i of
  (Binary B64 binAlu reg regimm) ->
  (Binary B32 binAlu reg regimm) ->
  where
    evalBinOp Add =
    evalBinOp Sub =
    evalBinOp Mul =
    evalBinOp Div =
    evalBinOp Or =
    evalBinOp And =
    evalBinOp Lsh =
    evalBinOp Rsh =
    evalBinOp Mod =
    evalBinOp Xor =
    evalBinOp Mov =
    evalBinOp Arsh =

  {-
    We need translator to some kind of bit-represenation for bitwise operations.(Probably use the known-to-be-one-bit-mask and unknow-bit-mask)
    For 32 bit, we need translater to 32 bit intervals...
    For all of these we will just translate back.
    Over/underflow out of scope for this project
    For difficult ones, where it is hard to know anything, we just conclude Top, (leave it for later).
    Most important thing is to always be sound (except for things that are declared out of scope, or just conclude TOP).
    EBPF instruction set for reference: https://docs.kernel.org/bpf/standardization/instruction-set.html?fbclid=IwY2xjawUWOdVwZG9mmin2V4dG4DYWVtAjExAHNydGMGYXBwX2lkATAAAR6m4sU0K9_QMRFuUQUFrUBvp493XfLm_apPryUdWNj3eXcUExmLalo3MGFihw_aem_22QlZTsjcQ3QsFpGnJPPtA
  -}
  (Unary bSize unAlu reg) -> undefined
  (Store bSize reg memoryOffset regimm) -> undefined -- memoryOffset is a (Maybe MemoryOffset)
  (Load bSize reg reg memoryOffset) -> undefined  -- memoryOffset is a (Maybe MemoryOffset)
  (LoadImm reg imm) -> undefined
  (LoadMapFd reg imm) -> undefined
  (LoadAbs bSize imm) -> undefined
  (LoadInd bSize reg imm) -> undefined
  (JCond jcmp reg regimm codeOffset) -> undefined
  {-
    Here we need to go from signed 64-bit intervals to unsigned ones:
    to start of with just translate to bit-mask representation, and then translate to unsigned for temp use...
  -}
  (Jmp CodeOffset) -> undefined
  (Call extern) -> undefined
  (Exit) -> undefined
evaluateTransition s (Assert j reg regimm) =
  case j of
    Jeq  -> undefined 
    Jgt  -> undefined
    Jge  -> undefined
    Jlt  -> undefined
    Jle  -> undefined
    Jset -> undefined
    Jne  -> undefined
    Jsgt -> undefined
    Jsge -> undefined
    Jslt -> undefined
    Jsle -> undefined
-}