module Ebpf.Lattice
  ( Lattice(..)
  )
where

class Lattice a where
  bottom :: a
  join :: a -> a -> a    -- ⊔, merge predecessors
  leq :: a -> a -> Bool -- ⊑, fixpoint termination
