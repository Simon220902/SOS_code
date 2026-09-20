-- The bit-tracking abstract domain: one (isOne, unknown) pair per bit. Bitwise ops belong here
-- rather than in Ebpf.Interval because they're genuinely per-bit, position-independent
-- operations -- an interval can't express "bit 3 is definitely 1, bits 0-2 unknown" -- unlike
-- shifts (see Ebpf.Shift), which are exact arithmetic on the value and don't need this domain.
module Ebpf.BitValues
  ( BitValues(..)
  , is1
  , isUnknown
  , and
  , or
  , xor
  )
where

import Prelude hiding (and, or)

import Ebpf.Lattice

newtype BitValues
  = BitValues [(Bool, Bool)]
  deriving (Show)

-- a bit's `isOne` flag is meaningless/don't-care when its `unknown` flag is True, but nothing
-- canonicalizes it to a fixed value, so two BitValues describing the same information can differ
-- structurally at unknown positions; derived (structural) Eq would wrongly call those unequal,
-- which broke `leq` (defined as `join x y == y`) for exactly that reason.
instance Eq BitValues where
  BitValues xs == BitValues ys =
    length xs == length ys && all id (zipWith bitEq xs ys)
    where
      bitEq (_, True) (_, True)   = True
      bitEq (a, False) (b, False) = a == b
      bitEq _ _                   = False

instance Lattice BitValues where
  bottom = BitValues []

  -- bottom (BitValues []) needs an explicit identity case, same as Interval's Bottom cases --
  -- without it, joining a not-yet-written memory byte (bottom) against a real 8-bit value would
  -- zip two different-length lists and silently truncate to length 0 instead of returning the
  -- real value.
  join (BitValues []) y = y
  join x (BitValues []) = x
  -- isOne is canonicalized to False wherever unknown is True (zipWith at the end), so a bit
  -- can never claim to be both unknown and definitely-1 at once.
  join x y = BitValues $ zipWith (\i u -> (i && not u, u)) newIs1Bits newUnknownBits
    where
      newIs1Bits = map (uncurry (&&)) $ zip (is1 x) (is1 y)
      newUnknownBits =
        let is1BitsDisagree = map (\ (a, b) -> not $ (a && b) || (not a && not b)) $ zip (is1 x) (is1 y)
        in map (uncurry (||)) $ zip is1BitsDisagree $ map (uncurry (||)) $ zip (isUnknown x) (isUnknown y)

  leq x y = join x y == y

is1 :: BitValues -> [Bool]
is1 (BitValues bvals) = map fst bvals

isUnknown :: BitValues -> [Bool]
isUnknown (BitValues bvals) = map snd bvals

-- isOne is canonicalized to False wherever unknown is True, same as join/or.
and :: BitValues -> BitValues -> BitValues
and (BitValues bits1) (BitValues bits2) =
  let isOnes = map (\(a, b) -> a && b) $ zip isOnes1 isOnes2
      unknown = map (\(a, b) -> a || b) $ zip unknown1 unknown2
  in BitValues $ zipWith (\i u -> (i && not u, u)) isOnes unknown
  where
    (isOnes1, unknown1) = unzip bits1
    (isOnes2, unknown2) = unzip bits2

-- old version used the raw isOne flags directly (`isOne1 || isOne2`) without checking their own
-- unknown flags first, so an actually-unknown bit with garbage isOne=True made the whole result
-- "definitely 1" even when the true result could still be 0 -- e.g.
-- or [(True,True)] [(False,False)] (bit1 unknown, bit2 definitely 0) gave definitely-1, but the
-- true OR could be 0 (if bit1 is 0) or 1 (if bit1 is 1): it should be unknown, not definitely 1.
-- or :: BitValues -> BitValues -> BitValues
-- or (BitValues bits1) (BitValues bits2) =
--   let isOnes = map (\(a, b) -> a || b) $ zip isOnes1 isOnes2
--       unknown = map (\(a, (b, isOne)) -> (a || b) && (not isOne)) $ zip unknown1 $ zip unknown2 isOnes
--   in BitValues $ zip isOnes unknown
--   where
--     (isOnes1, unknown1) = unzip bits1
--     (isOnes2, unknown2) = unzip bits2

or :: BitValues -> BitValues -> BitValues
or (BitValues bits1) (BitValues bits2) = BitValues $ zipWith orBit bits1 bits2
  where
    orBit (isOne1, unknown1) (isOne2, unknown2) =
      let definitelyOne1  = isOne1 && not unknown1
          definitelyOne2  = isOne2 && not unknown2
          definitelyZero1 = not isOne1 && not unknown1
          definitelyZero2 = not isOne2 && not unknown2
          resultOne  = definitelyOne1 || definitelyOne2
          resultZero = definitelyZero1 && definitelyZero2
      in (resultOne, not resultOne && not resultZero)

-- isOne is canonicalized to False wherever unknown is True, same as join/or/and.
xor :: BitValues -> BitValues -> BitValues
xor (BitValues bits1) (BitValues bits2) =
  let isOnes = map (\((isOne1, isZero1), (isOne2, isZero2)) -> isOne1 && isZero2 || isOne2 && isZero1) $ zip (zip isOnes1 isZero1) (zip isOnes2 isZero2)
      unknown = map (\(a, b) -> a || b) $ zip unknown1 unknown2
  in BitValues $ zipWith (\i u -> (i && not u, u)) isOnes unknown
  where
    (isOnes1, unknown1) = unzip bits1
    (isOnes2, unknown2) = unzip bits2
    isZero1 = map (\(isOne, unknown) -> not isOne && not unknown) $ zip isOnes1 unknown1
    isZero2 = map (\(isOne, unknown) -> not isOne && not unknown) $ zip isOnes2 unknown2
