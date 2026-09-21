module Ebpf.Lattice
  ( Lattice(..)
  )
where

class Lattice a where
  bottom :: a
  join :: a -> a -> a
  leq :: a -> a -> Bool