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
      newIs1Bits = map (uncurry (&&)) $ zip (is1Bits x) (is1Bits y)
      newUnknownBits =
        let is1BitsDisagree = map (\ (a, b) -> not $ (a && b) || (not a && not b)) $ zip (is1Bits x) (is1Bits y)
        in map (uncurry (||)) $ zip is1BitsDisagree $ map (uncurry (||)) $ zip (unknownBits x) (unknownBits y)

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
    regs = fromList [(Reg i, Bottom) | i <- [0..10]] -- Interval64?
  , mem = fromList [(i, Bottom) | i <- [0..511]] -- Interval8?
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

addition :: (Ord a, Bounded a) => Interval a -> Interval a -> Interval a
addition Bottom y = y
addition x Bottom = x
addition (Interval a1 b1) (Interval a2 b2) = 
  Interval (a1+a2) (b1+b2)

subtraction :: (Ord a, Bounded a) => Interval a -> Interval a -> Interval a
subtraction Bottom (Interval a b) =  Interval (-a) (-b)
subtraction x Bottom = x
subtraction (Interval a1 b1) (Interval a2 b2) = 
  Interval (a1-b2) (b1-a2)

multiplication :: (Ord a, Bounded a) => Interval a -> Interval a -> Interval a
multiplication (Interval a1 b1) (Interval a2 b2) = 
  Interval (a1 * a2) (b1 * b2)

division :: (Ord a, Bounded a) => Interval a -> Interval a -> Interval a
division (Interval a1 b1) (Interval a2 b2) = 
  Interval (a1 / b2) (b1 / a2)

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


modulo :: (Ord a, Bounded a) => Interval a -> Interval a -> Interval a
modulo Bottom _ = Bottom
modulo _ Bottom = Bottom
modulo (Interval a1 b1) (Interval  a2 b2)
  | a2 < 0 || b2 < 0           = modulo (Interval a1 b1) (Interval (abs a2) (abs b2)) -- we can interpret 
  | a1 < 0 || b1 < 0           = Interval 0 maxBound -- this case is finnicky, so we're overestimating for now. TODO
  | abs b1 < a2                = Interval a1 b1
  | abs b1 < b2                = Interval 0 b1
  | otherwise                  = Interval 0 (b2-1)

lsh :: (Ord a, Bounded a) => Interval a -> Interval a -> Interval a
lsh Bottom _ = Bottom
lsh _ Bottom = Bottom
lsh (Interval a b) i = 
  Interval (a * 2^i) (b * 2^i)
  
arsh :: (Ord a, Bounded a) => Interval a -> Interval a -> Interval a
arsh Bottom _ = Bottom
arsh _ Bottom = Bottom
arsh (Interval a b) 0 = Interval a b
arsh (Interval a b) i = Interval ((a `mod` 2^(i-1)) / (2^i)) ((b `mod` 2^(i-1)) / (2^i))

-- the ebpf docs say the sign bit on a2 and b2 are masked out, so this is sound.
rsh :: (Ord a, Bounded a) => Interval a -> Interval a -> Interval a
rsh Bottom _ = Bottom
rsh _ Bottom = Bottom
rsh (Interval a1 b1) (Interval a2 b2)
  | a2 < 0 && b2 < 0            = rsh (Interval a1 b1) (Interval (b2 .&. maxBound) (a2 .&. maxBound)) -- if shift range is negative, apply mask to both and get a new range
  | a2 < 0                      = rsh (Interval a1 b1) (Interval 0 maxBound) -- if shift range is partly negative and passes 0, it can be any positive value after masking
  | a1 >= 0 && b1 >= 0          = Interval (shiftRL a1 b2) (shiftRL b1 a2)
  | b1 < 0 && b1 < 0            = Interval (shiftRL b1 a2) (shiftRL a1 b2) -- the smaller number will always become the larger number when shifting negative numbers.
  | otherwise {- a1<0, b1>=0 -} = Interval 0 maxBound -- since the range goes through 0 and is partially negative, the result after shift can have any positive value.


-- logical right shift helper
shiftRL :: (Integral a) => a -> Int -> a
shiftRL a b = 
  let shiftOnce = 1 + maxBound + shiftR a 1
  in shiftR shiftOnce (b-1)



------------------------------------------------------------------------------------------------------------------------

{-
evaluateTransition :: State -> (Trans, Label) -> State
evaluateTransition s Unconditional = s
evaluateTransition s (NonCF i) = case i of 
  (Binary bSize binAlu reg regimm) -> undefined
  {-
    We need translator to some kind of bit-represenation for bitwise operations.(Probably use the known-to-be-one-bit-mask and unknow-bit-mask)
    For 32 bit, we need translater to 32 bit intervals...
    For all of these we will just translate back.
    Over/underflow out of scope for this project
    For difficult ones, where it is hard to know anything, we just conclude Top, (leave it for later).
    Most important thing is to always be sound (except for things that are declared out of scope, or just conclude TOP).
    EBPF instruction set for reference: https://docs.kernel.org/bpf/standardization/instruction-set.html?fbclid=IwY2xjawUWOdVwZG9mA2V4dG4DYWVtAjExAHNydGMGYXBwX2lkATAAAR6m4sU0K9_QMRFuUQUFrUBvp493XfLm_apPryUdWNj3eXcUExmLalo3MGFihw_aem_22QlZTsjcQ3QsFpGnJPPtA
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