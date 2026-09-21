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
import Data.Function

newtype BitValues
  = BitValues [(Bool, Bool)]
  deriving (Show)

instance Eq BitValues where
  BitValues xs == BitValues ys =
    length xs == length ys && all id (zipWith bitEq xs ys)
    where
      bitEq (_, True) (_, True)   = True
      bitEq (a, False) (b, False) = a == b
      bitEq _ _                   = False

instance Lattice BitValues where
  bottom = BitValues []

  join (BitValues []) y = y
  join x (BitValues []) = x
  join x y = BitValues $ zipWith (\i u -> (i && not u, u)) newIs1Bits newUnknownBits
    where
      newIs1Bits = zipWith (&&) (is1 x) (is1 y)
      newUnknownBits =
        let is1BitsDisagree = zipWith (\a b -> not $ (a && b) || (not a && not b)) (is1 x) (is1 y)
        in zipWith (||) is1BitsDisagree $ zipWith (||) (isUnknown x) (isUnknown y)
  leq x y = join x y == y

is1 :: BitValues -> [Bool]
is1 (BitValues bvals) = map fst bvals

isUnknown :: BitValues -> [Bool]
isUnknown (BitValues bvals) = map snd bvals

and :: BitValues -> BitValues -> BitValues
and (BitValues bits1) (BitValues bits2) =
  let isOnes = zipWith (&&) isOnes1 isOnes2
      isZero = zipWith (||) isZero1 isZero2
      unknown = zipWith3 (\z a b -> not z && (a || b)) isZero unknown1 unknown2
  in BitValues $ zipWith (\i u -> (i && not u, u)) isOnes unknown
  where
    (isOnes1, unknown1) = unzip bits1
    (isOnes2, unknown2) = unzip bits2
    isZero1 = zipWith ((&&) `on` not) isOnes1 unknown1
    isZero2 = zipWith ((&&) `on` not) isOnes2 unknown2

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

xor :: BitValues -> BitValues -> BitValues
xor (BitValues bits1) (BitValues bits2) =
  let isOnes = zipWith (\(isOne1, isZero1) (isOne2, isZero2) -> isOne1 && isZero2 || isOne2 && isZero1) (zip isOnes1 isZero1) (zip isOnes2 isZero2)
      unknown = zipWith (||) unknown1 unknown2
  in BitValues $ zipWith (\i u -> (i && not u, u)) isOnes unknown
  where
    (isOnes1, unknown1) = unzip bits1
    (isOnes2, unknown2) = unzip bits2
    isZero1 = zipWith ((&&) `on` not) isOnes1 unknown1
    isZero2 = zipWith ((&&) `on` not) isOnes2 unknown2
