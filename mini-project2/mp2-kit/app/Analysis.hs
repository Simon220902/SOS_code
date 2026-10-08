module Analysis
  ( safeAccesses
  , accessOf
  , registersBefore,
    safeAccessesGuardZone
  ) where

import Data.Map (Map)
import qualified Data.Map as Map
import qualified Data.Set as S

import Ebpf.Asm
import Analysis.Cfg (Label, cfg, label)
import Analysis.FixpointSolver (solve)
import Analysis.State
import Analysis.Value

-- | The state before every instruction.
analyse :: Program -> Map Label State
analyse p = solve [0 .. length p - 1] (cfg p)

-- | The base register and the offset of a load or store.
accessOf :: Instruction -> Maybe (Reg, Integer)
accessOf i =
  case i of
    Load B32 _ s moff -> Just (s, maybe 0 toInteger moff)
    Store B32 d moff _ -> Just (d, maybe 0 toInteger moff)
    _ -> Nothing

-- | The code addresses of the accesses that need no check: those whose
-- address lies in the data region, and those that no run reaches.
safeAccesses :: Program -> S.Set Int
safeAccesses p =
  S.fromList
    [ a
    | (a, i) <- label p
    , Just (s, o) <- [accessOf i]
    , let st = lookup' a states
    , st == emptyState || inRegion (regValue st s) o
    ]
  where
    states = analyse p 
  
safeAccessesGuardZone :: Program -> S.Set Int
safeAccessesGuardZone p =
  S.fromList
    [ a
    | (a, i) <- label p
    , Just (s, o) <- [accessOf i]
    , let st = lookup' a states
    , st == emptyState || inGuardZone (regValue st s) o
    ]
  where
    states = analyse p

-- | For the reports of sfi-rewrite: the registers that the analysis
-- knows something about before every address (Nothing: unreachable).
registersBefore :: Program -> Int -> Maybe [(Int, String)]
registersBefore p = \a ->
  let st = lookup' a states
  in if st == emptyState
       then Nothing
       else Just [ (r, showValue v) | (Reg r, v) <- Map.toList (regs st), v /= top ]
  where
    states = analyse p
