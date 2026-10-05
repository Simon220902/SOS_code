-- | The lattice interface, as in mini-project 1 (Ebpf.Lattice).
module Analysis.Lattice
  ( Lattice(..)
  )
where

-- | bottom: no value at all (an unreachable program point);
--   join:   a value that covers both arguments;
--   leq:    x `leq` y if every word that x stands for is one of y's.
class Lattice a where
  bottom :: a
  join :: a -> a -> a
  leq :: a -> a -> Bool
