module Main (main) where

import qualified Data.Set as Set
import qualified Data.Map as Map
import Data.List (nub)
import Data.Int (Int64)
import Data.Word (Word8, Word64, byteSwap64)
import qualified Data.Bits as Bits
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck

import Ebpf.Asm
import Ebpf.AsmParser (parseFromFile)
import Ebpf.Cfg
import qualified Ebpf.FixpointSolver as FP

main :: IO ()
main = defaultMain tests

tests :: TestTree
tests = testGroup "Arithmetic/Bit-wise/Comparison Operators" [ intervalPropertyTests ]

--------------------------------------------------------------------------------
-- Interval / bit-domain operator soundness properties
--
-- The one property that actually matters for an abstract transformer is
-- soundness: for x in [lo1,hi1], y in [lo2,hi2], the concrete op applied to
-- x and y must land inside the abstract op's result interval. Everything
-- below is that same shape, specialised per operator.
--------------------------------------------------------------------------------

contains :: Ord a => FP.Interval a -> a -> Bool
contains FP.Bottom _          = False
contains (FP.Interval lo hi) v = lo <= v && v <= hi

-- clamped so +,-,* don't hit the already-flagged, out-of-scope Int64 overflow case
genInterval :: Gen (FP.Interval Int64)
genInterval = do
  x <- choose (-2^20, 2^20)
  y <- choose (-2^20, 2^20)
  pure $ FP.Interval (min x y) (max x y)

-- exercises both in-range (0-63) and out-of-range shift counts, so the
-- masking logic itself gets tested, not just the arithmetic
genShiftAmount :: Gen (FP.Interval Int64)
genShiftAmount = do
  x <- choose (-100, 100)
  y <- choose (-100, 100)
  pure $ FP.Interval (min x y) (max x y)

-- checks all 9 combinations of {lo, hi, a random interior point} for each operand
-- are within the resulting interval
soundBinOp :: (FP.Interval Int64 -> FP.Interval Int64 -> FP.Interval Int64)
           -> (Int64 -> Int64 -> Int64)
           -> Property
soundBinOp absOp concOp =
  forAll genInterval $ \ix@(FP.Interval lo1 hi1) ->
  forAll genInterval $ \iy@(FP.Interval lo2 hi2) ->
  forAll (choose (lo1,hi1)) $ \xMid ->
  forAll (choose (lo2,hi2)) $ \yMid ->
    conjoin [ contains (absOp ix iy) (concOp x y)
            | x <- [lo1, hi1, xMid]
            , y <- [lo2, hi2, yMid]
            ]

soundShift :: (BSize -> FP.Interval Int64 -> FP.Interval Int64 -> FP.Interval Int64)
           -> (BSize -> Int64 -> Int64 -> Int64)
           -> Gen (FP.Interval Int64)
           -> Property
soundShift absOp concOp genValue =
  forAll (elements [B32, B64]) $ \bsize ->
  forAll genValue $ \iv@(FP.Interval lo1 hi1) ->
  forAll genShiftAmount $ \ii@(FP.Interval lo2 hi2) ->
  forAll (choose (lo1,hi1)) $ \xMid ->
  forAll (choose (lo2,hi2)) $ \iMid ->
    conjoin [ contains (absOp bsize iv ii) (concOp bsize x i)
            | x <- [lo1, hi1, xMid]
            , i <- [lo2, hi2, iMid]
            ]

shiftMaskRef :: BSize -> Int64
shiftMaskRef B64 = 0x3F
shiftMaskRef _   = 0x1F -- B32 (and B16/B8, which are invalid operand sizes here anyway)

-- concrete references for the masked shift semantics: "dst <<= (src & mask)" etc,
-- straight from the kernel's eBPF ISA spec
concLsh :: BSize -> Int64 -> Int64 -> Int64
concLsh bsize x i = x * 2 ^ (i Bits..&. shiftMaskRef bsize)

concArsh :: BSize -> Int64 -> Int64 -> Int64
concArsh bsize x i = x `div` 2 ^ (i Bits..&. shiftMaskRef bsize)

concRsh :: BSize -> Int64 -> Int64 -> Int64
concRsh bsize x i =
  fromIntegral ((fromIntegral x :: Word64) `div` 2 ^ (i Bits..&. shiftMaskRef bsize))

-- per the kernel's eBPF ISA spec: "dst = (src != 0) ? (dst / src) : 0" / "... dst % src ... : dst"
-- -- unsigned div/mod, with division by zero defined as 0 and modulo by zero leaving dst unchanged
uDiv, uMod :: Int64 -> Int64 -> Int64
uDiv x 0 = 0
uDiv x y = fromIntegral ((fromIntegral x :: Word64) `div` fromIntegral y)
uMod x 0 = x
uMod x y = fromIntegral ((fromIntegral x :: Word64) `mod` fromIntegral y)

soundNarrow :: (FP.Interval Int64 -> FP.Interval Int64 -> (FP.Interval Int64, FP.Interval Int64))
            -> (Int64 -> Int64 -> Bool)
            -> Property
soundNarrow absOp rel =
  forAll genInterval $ \ix@(FP.Interval lo1 hi1) ->
  forAll genInterval $ \iy@(FP.Interval lo2 hi2) ->
  forAll (choose (lo1,hi1)) $ \xMid ->
  forAll (choose (lo2,hi2)) $ \yMid ->
    conjoin [ rel x y ==> let (nx, ny) = absOp ix iy in contains nx x && contains ny y
            | x <- [lo1, hi1, xMid]
            , y <- [lo2, hi2, yMid]
            ]

-- interval that contains v (to satisfy jeq precondition)
genIntervalContaining :: Int64 -> Gen (FP.Interval Int64)
genIntervalContaining v = do
  loOff <- choose (0, 2^20)
  hiOff <- choose (0, 2^20)
  pure $ FP.Interval (v - loOff) (v + hiOff)

soundJeq :: Property
soundJeq =
  forAll genInterval $ \ix@(FP.Interval lo1 hi1) ->
  forAll (choose (lo1,hi1)) $ \x ->
  forAll (genIntervalContaining x) $ \iy ->
    let (nx, ny) = FP.jeq ix iy in contains nx x && contains ny x

uGt, uGe, uLt, uLe :: Int64 -> Int64 -> Bool
uGt x y = (fromIntegral x :: Word64) >  fromIntegral y
uGe x y = (fromIntegral x :: Word64) >= fromIntegral y
uLt x y = (fromIntegral x :: Word64) <  fromIntegral y
uLe x y = (fromIntegral x :: Word64) <= fromIntegral y

genBitValues :: Gen FP.BitValues
genBitValues = FP.BitValues <$> vectorOf 64 genBitPair
  where
    genBitPair = do
      unknown <- arbitrary
      isOne <- if unknown then pure False else arbitrary
      pure (isOne, unknown)

genConcreteFor :: FP.BitValues -> Gen [Bool]
genConcreteFor (FP.BitValues bs) = mapM pick bs
  where pick (isOne, unknown) = if unknown then arbitrary else pure isOne

toBitValues :: [Bool] -> FP.BitValues
toBitValues bits = FP.BitValues [(b, False) | b <- bits]

soundBitOp :: (FP.BitValues -> FP.BitValues -> FP.BitValues)
           -> (Bool -> Bool -> Bool)
           -> Property
soundBitOp absOp concOp =
  forAll genBitValues $ \bv1 ->
  forAll genBitValues $ \bv2 ->
  forAll (genConcreteFor bv1) $ \bits1 ->
  forAll (genConcreteFor bv2) $ \bits2 ->
    let concreteResult = toBitValues (zipWith concOp bits1 bits2)
    in FP.leq concreteResult (absOp bv1 bv2)

intervalPropertyTests :: TestTree
intervalPropertyTests = testGroup "interval/bit-domain operators"
  [ testGroup "arithmetic soundness"
      [ testProperty "addition"       $ soundBinOp FP.addition (+)
      , testProperty "subtraction"    $ soundBinOp FP.subtraction (-)
      , testProperty "multiplication" $ soundBinOp FP.multiplication (*)
      , testProperty "division" $ soundBinOp FP.division uDiv
      , testProperty "modulo"   $ soundBinOp FP.modulo   uMod
      , testProperty "neg" $
          forAll genInterval $ \ix@(FP.Interval lo hi) ->
          forAll (choose (lo,hi)) $ \x ->
            contains (FP.neg ix) (negate x)
      ]
  , testGroup "shift soundness"
      [ testProperty "lsh"  $ soundShift FP.lsh  concLsh  genInterval
      , testProperty "arsh" $ soundShift FP.arsh concArsh genInterval
      , testProperty "rsh"  $ soundShift FP.rsh  concRsh  genInterval
      ]
  , testGroup "jump-comparison soundness"
      [ testProperty "jeq"  $ soundJeq
      , testProperty "jne"  $ soundNarrow FP.jne  (/=)
      , testProperty "jgt"  $ soundNarrow FP.jgt  uGt
      , testProperty "jge"  $ soundNarrow FP.jge  uGe
      , testProperty "jlt"  $ soundNarrow FP.jlt  uLt
      , testProperty "jle"  $ soundNarrow FP.jle  uLe
      , testProperty "jsgt" $ soundNarrow FP.jsgt (>)
      , testProperty "jsge" $ soundNarrow FP.jsge (>=)
      , testProperty "jslt" $ soundNarrow FP.jslt (<)
      , testProperty "jsle" $ soundNarrow FP.jsle (<=)
      ]
  , testGroup "bit-domain operators"
      [ testProperty "and" $ soundBitOp FP.and (&&)
      , testProperty "or"  $ soundBitOp FP.or  (||)
      , testProperty "xor" $ soundBitOp FP.xor (/=)
      ]
  ]
