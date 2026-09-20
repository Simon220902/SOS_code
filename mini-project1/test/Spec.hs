module Main (main) where

import qualified Data.Set as Set
import qualified Data.Map as Map
import Data.Int (Int64)
import Data.Word (Word64, byteSwap64)
import qualified Data.Bits as Bits
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck

import Ebpf.Asm
import Ebpf.AsmParser (parseFromFile)
import Ebpf.Cfg
import qualified Ebpf.FixpointSolver as FP

-- These only exercise the starter-code plumbing (parsing + CFG
-- construction); the actual interval-analysis tests belong here once
-- that work starts.

main :: IO ()
main = defaultMain tests

tests :: TestTree
tests = testGroup "plumbing"
  [ unitTests
  , propertyTests
  , intervalPropertyTests
  , wellformednessTests
  , endToEndTests
  ]

unitTests :: TestTree
unitTests = testGroup "unit"
  [ testCase "add.asm parses and yields a non-empty CFG" $ do
      res <- parseFromFile "examples/add.asm"
      case res of
        Left err   -> assertFailure ("parse failed: " ++ show err)
        Right prog -> assertBool "expected at least one CFG edge" (not (Set.null (cfg prog)))
  ]

--------------------------------------------------------------------------------
-- End-to-end: run the whole solve pipeline (parse -> CFG -> fixpoint) on real example
-- programs and check the answer at Exit against what the program is actually supposed to
-- compute. This is the test that answers "does the analysis actually work" rather than just
-- "is each operator individually sound" -- straight-line code should come out exactly precise;
-- a loop-carried accumulator is only guaranteed to soundly *contain* the right answer, since
-- widen/narrow trades precision for guaranteed termination. In sum_five.asm's case it goes all
-- the way to Top: once widening pushes r0 to an extreme bound, every narrowing round's fresh
-- recomputation involves adding to that extreme, which the now-overflow-checked `addition`
-- (Ebpf.Interval.safeInterval) correctly reports as "could overflow" rather than silently
-- wrapping to some finite-looking (but not actually justified) value the way it used to --
-- so there's nothing tighter for narrowing to ever adopt. Sound either way, just far less
-- precise now than the old wrap-silently version happened to look.
--------------------------------------------------------------------------------

r0AtLabel :: Label -> Map.Map Label FP.State -> Maybe FP.Interval64
r0AtLabel l states = Map.lookup (Reg 0) . FP.regs =<< Map.lookup l states

exitLabelOf :: [Instruction] -> Label
exitLabelOf prog = head [i | (i, Exit) <- zip [0 ..] prog]

solveFile :: String -> IO ([Instruction], Map.Map Label FP.State)
solveFile file = do
  Right prog <- parseFromFile file
  let result = FP.solve [0 .. length prog - 1] (cfg prog)
  pure (prog, result)

endToEndTests :: TestTree
endToEndTests = testGroup "end-to-end: solve on example programs"
  [ testCase "add.asm: r0 == 42 exactly (straight-line code gets full precision)" $ do
      (prog, result) <- solveFile "examples/add.asm"
      r0AtLabel (exitLabelOf prog) result @?= Just (FP.Interval 42 42)
  , testCase "sum_five.asm: r0 ends up Top (sound, but widen/narrow can't recover any precision for this accumulator -- see the comment above)" $ do
      (prog, result) <- solveFile "examples/sum_five.asm"
      r0AtLabel (exitLabelOf prog) result @?= Just (FP.Interval minBound maxBound)
  , testCase "store_load.asm: r0 == 7 exactly (memory model round-trips precisely)" $ do
      (prog, result) <- solveFile "examples/store_load.asm"
      r0AtLabel (exitLabelOf prog) result @?= Just (FP.Interval 7 7)
  ]

instance Arbitrary Jcmp where
  arbitrary = elements [Jeq, Jne, Jgt, Jge, Jlt, Jle, Jsgt, Jsge, Jslt, Jsle]

propertyTests :: TestTree
propertyTests = testGroup "property"
  [ testProperty "neg is involutive" $ \c -> neg (neg c) == c
  ]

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

-- checks all 9 combinations of {lo, hi, a random interior point} for each operand, not just one
-- random point per operand -- boundary values are exactly where interval-arithmetic off-by-one
-- bugs concentrate (several of the ones found earlier this session were boundary-specific), and
-- a single random sample per trial has no particular reason to land on lo or hi.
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

-- same boundary-combination idea as soundBinOp: {lo, hi, random-interior} for both the value
-- and the shift amount, all 9 combinations checked per trial.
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

-- jump-comparison ops narrow rather than compute: if the concrete relation actually held for
-- x,y, x must survive narrowing. Same boundary-combination idea as soundBinOp/soundShift: all
-- 9 combinations of {lo, hi, random-interior} per trial, each independently guarded by its own
-- precondition (most jump comparisons are exactly the class of bug this already caught once --
-- jsgt/jsge/jslt/jsle's off-by-one was boundary-specific).
soundNarrow :: (FP.Interval Int64 -> FP.Interval Int64 -> FP.Interval Int64)
            -> (Int64 -> Int64 -> Bool)
            -> Property
soundNarrow absOp rel =
  forAll genInterval $ \ix@(FP.Interval lo1 hi1) ->
  forAll genInterval $ \iy@(FP.Interval lo2 hi2) ->
  forAll (choose (lo1,hi1)) $ \xMid ->
  forAll (choose (lo2,hi2)) $ \yMid ->
    conjoin [ rel x y ==> contains (absOp ix iy) x
            | x <- [lo1, hi1, xMid]
            , y <- [lo2, hi2, yMid]
            ]

-- dedicated for jeq: two independently-random ~2^21-wide intervals essentially never share a
-- point, so the generic soundNarrow above discarded all 1000 tries trying (==). This constructs
-- iy to be guaranteed to contain x, so the x==y precondition holds by construction instead.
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
    contains (FP.jeq ix iy) x

uGt, uGe, uLt, uLe :: Int64 -> Int64 -> Bool
uGt x y = (fromIntegral x :: Word64) >  fromIntegral y
uGe x y = (fromIntegral x :: Word64) >= fromIntegral y
uLt x y = (fromIntegral x :: Word64) <  fromIntegral y
uLe x y = (fromIntegral x :: Word64) <= fromIntegral y

-- BitValues: a bit can be known-1, known-0, or unknown. Pick a concrete bit
-- pattern consistent with a given BitValues (fixed where known, free where not).
-- Only generates wellformed values (isOne is forced False under unknown) -- generating
-- contradictory ones here would let a pure passthrough like changeEndianess "inherit" a
-- contradiction from its input without that being a bug in changeEndianess itself.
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

--------------------------------------------------------------------------------
-- Wellformedness: every Interval an operator produces must have lo <= hi, and every
-- BitValues must be non-contradictory (a bit can't be both unknown and definitely-1).
-- These are checks on the *shape* of a result, independent of whether it's sound --
-- a function could vacuously satisfy soundness while still emitting garbage bounds.
--------------------------------------------------------------------------------

wellformedInterval :: Ord a => FP.Interval a -> Bool
wellformedInterval FP.Bottom          = True
wellformedInterval (FP.Interval lo hi) = lo <= hi

wellformedBV :: FP.BitValues -> Bool
wellformedBV (FP.BitValues bs) = all (\(isOne, unknown) -> not (isOne && unknown)) bs

wellformedAfterBinOp :: (FP.Interval Int64 -> FP.Interval Int64 -> FP.Interval Int64) -> Property
wellformedAfterBinOp absOp =
  forAll genInterval $ \ix ->
  forAll genInterval $ \iy ->
    wellformedInterval (absOp ix iy)

wellformedAfterShift :: (BSize -> FP.Interval Int64 -> FP.Interval Int64 -> FP.Interval Int64)
                      -> Gen (FP.Interval Int64) -> Property
wellformedAfterShift absOp genValue =
  forAll (elements [B32, B64]) $ \bsize ->
  forAll genValue $ \iv ->
  forAll genShiftAmount $ \ii ->
    wellformedInterval (absOp bsize iv ii)

wellformedAfterBitOp :: (FP.BitValues -> FP.BitValues -> FP.BitValues) -> Property
wellformedAfterBitOp absOp =
  forAll genBitValues $ \bv1 ->
  forAll genBitValues $ \bv2 ->
    wellformedBV (absOp bv1 bv2)

wellformednessTests :: TestTree
wellformednessTests = testGroup "wellformedness"
  [ testGroup "Interval: lo <= hi"
      [ testProperty "addition"       $ wellformedAfterBinOp FP.addition
      , testProperty "subtraction"    $ wellformedAfterBinOp FP.subtraction
      , testProperty "multiplication" $ wellformedAfterBinOp FP.multiplication
      , testProperty "division"       $ wellformedAfterBinOp FP.division
      , testProperty "modulo"         $ wellformedAfterBinOp FP.modulo
      , testProperty "neg"            $ forAll genInterval $ wellformedInterval . FP.neg
      , testProperty "lsh"  $ wellformedAfterShift FP.lsh  genInterval
      , testProperty "arsh" $ wellformedAfterShift FP.arsh genInterval
      , testProperty "rsh"  $ wellformedAfterShift FP.rsh  genInterval
      , testProperty "jeq"  $ wellformedAfterBinOp FP.jeq
      , testProperty "jne"  $ wellformedAfterBinOp FP.jne
      , testProperty "jgt"  $ wellformedAfterBinOp FP.jgt
      , testProperty "jge"  $ wellformedAfterBinOp FP.jge
      , testProperty "jlt"  $ wellformedAfterBinOp FP.jlt
      , testProperty "jle"  $ wellformedAfterBinOp FP.jle
      , testProperty "jset" $ wellformedAfterBinOp FP.jset
      , testProperty "jsgt" $ wellformedAfterBinOp FP.jsgt
      , testProperty "jsge" $ wellformedAfterBinOp FP.jsge
      , testProperty "jslt" $ wellformedAfterBinOp FP.jslt
      , testProperty "jsle" $ wellformedAfterBinOp FP.jsle
      , testProperty "le" $
          forAll (elements [B32, B64]) $ \bsize -> forAll genInterval $ wellformedInterval . FP.le bsize
      , testProperty "be" $
          forAll (elements [B32, B64]) $ \bsize -> forAll genInterval $ wellformedInterval . FP.be bsize
      ]
  , testGroup "BitValues: not (isOne && unknown) at any bit"
      [ testProperty "and"  $ wellformedAfterBitOp FP.and
      , testProperty "or"   $ wellformedAfterBitOp FP.or
      , testProperty "xor"  $ wellformedAfterBitOp FP.xor
      , testProperty "join" $ wellformedAfterBitOp FP.join
      , testProperty "changeEndianess" $
          forAll (elements [B32, B64]) $ \bsize ->
          forAll genBitValues $ \bv ->
            wellformedBV (FP.changeEndianess bsize bv)
      , testProperty "interval64ToBitValues" $
          forAll genInterval $ wellformedBV . FP.interval64ToBitValues
      ]
  ]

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
      -- lsh's Int64-overflow gap and rsh's corner-swap/sign-bit-transition bugs are all fixed
      -- now (see Ebpf.Shift/Ebpf.Interval's safeInterval) -- no more expectFailure-wrapped
      -- known-unsound operators left in this group.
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
      , testProperty "jset" $ soundNarrow FP.jset (\x y -> x Bits..&. y /= 0)
      ]
  , testGroup "bit-domain operators"
      [ testProperty "and" $ soundBitOp FP.and (&&)
      , testProperty "or"  $ soundBitOp FP.or  (||)
      , testProperty "xor" $ soundBitOp FP.xor (/=)
      , testProperty "changeEndianess is involutive" $
          forAll (elements [B32, B64]) $ \bsize ->
          forAll genBitValues $ \bv ->
            FP.changeEndianess bsize (FP.changeEndianess bsize bv) == bv
      , testProperty "le matches byteSwap64 (point intervals)" $ \x ->
          FP.le B64 (FP.Interval x x) ==
            FP.Interval (fromIntegral (byteSwap64 (fromIntegral x :: Word64)))
                        (fromIntegral (byteSwap64 (fromIntegral x :: Word64)))
      ]
  ]
