module Ebpf.SecurityLevel
  ( SecurityLevel (..)
  )
where

import Ebpf.Lattice

data SecurityLevel
  = Low
  | High
  deriving (Eq, Show)

instance Lattice SecurityLevel where
  bottom = Low

  join Low y = y
  join x Low = x
  join High High = High

  leq High Low = False
  leq _ _ = True

