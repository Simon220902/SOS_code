module Ebpf.PostDominanceFrontier
  ( CD
  , calculateCD
  , pc
  )
where

import Data.Map (Map)
import Data.Set (Set)

import Ebpf.Asm (Reg, RegImm)
import Ebpf.Cfg (CFG, Label, Trans(..))
import Ebpf.Lattice
import Ebpf.SecurityLevel
import Ebpf.State
import qualified Data.Map as Map
import qualified Data.Set as Set

-- For each branch label, the labels it controls (see calculateCD).
type CD = Map Label (Set Label)

type Successors = Map Label [Label]

-- The operands compared by the conditional jump at each branch label.
type Conditions = Map Label (Reg, RegImm)

-- CD(b) is the set of labels whose execution branch b decides, directly or
-- transitively. n depends directly on b when b has a successor s such that n
-- post-dominates s, but n does not strictly post-dominate b. If n is itself a
-- branch, everything that depends on n also depends on b.
calculateCD :: CFG -> CD
calculateCD cfg = Map.map transitiveClosure direct
  where
    succs = successors cfg
    pdom = postDominators succs
    pdomOf n = Map.findWithDefault (Set.singleton n) n pdom
    strictPdomOf n = Set.delete n (pdomOf n)

    direct = Map.fromListWith Set.union
      [(b, pdomOf s `Set.difference` strictPdomOf b) |
         b <- Map.keys (conditions cfg),
         s <- successorsOf succs b]

    directOf l = Map.findWithDefault Set.empty l direct

    -- a search that skips labels it has already seen, since CD can be cyclic
    -- (in a loop, 1 ∈ CD(2) and 2 ∈ CD(1))
    transitiveClosure = go Set.empty
      where
        go seen todo = case Set.minView todo of
          Nothing -> seen
          Just (n, rest)
            | n `Set.member` seen -> go seen rest
            | otherwise           -> go (Set.insert n seen) (rest `Set.union` directOf n)

-- Every label appears as a key, exits with [].
successors :: CFG -> Successors
successors cfg = Map.fromListWith (++) (edges ++ allLabels)
  where
    edges = [(from, [to]) | (from, _, to) <- Set.toList cfg]
    allLabels = [(l, []) | (from, _, to) <- Set.toList cfg, l <- [from, to]]

successorsOf :: Successors -> Label -> [Label]
successorsOf succs n = Map.findWithDefault [] n succs

-- Both outgoing Assert edges of a branch compare the same operands, so it does
-- not matter which one we take.
conditions :: CFG -> Conditions
conditions cfg = Map.fromList [(b, (r, ri)) | (b, Assert _ r ri, _) <- Set.toList cfg]

-- pdom(n) = {n} ∪ ⋂ { pdom(s) | s ∈ succ(n) }
-- Exits start at {n}, everything else at the full label set, and we iterate
-- down to the greatest fixpoint.
-- pdom(n) = all labels a run "can" visit from n
postDominators :: Successors -> Map Label (Set Label)
postDominators succs = fixpoint (Map.mapWithKey initial succs)
  where
    allLabels = Map.keysSet succs

    initial n [] = Set.singleton n
    initial _ _  = allLabels

    -- One round of the equation for label n with successors ss,
    -- using the post-dominator sets from the previous round.
    step pdom n ss = case ss of
      [] -> Set.singleton n
      _  -> Set.insert n (intersectAll (map lookupPdom ss))
      where
        lookupPdom s = Map.findWithDefault Set.empty s pdom
        intersectAll = foldr1 Set.intersection

    fixpoint pdom =
      let pdom' = Map.mapWithKey (step pdom) succs
      in if pdom' == pdom then pdom else fixpoint pdom'


-- pc(n) = ⊔ { level(b) | n ∈ CD(b) }
-- CD is already transitively closed, so this covers the branches n depends on
-- through other branches too.
pc :: CFG -> CD -> Map Label State -> Label -> SecurityLevel
pc cfg cd states n =
  foldr (join . level (conditions cfg) states) bottom
    [b | (b, dependents) <- Map.toList cd, n `Set.member` dependents]

-- The security level of the condition at branch b, i.e. the join of the levels
-- of its two operands in the state at b.
level :: Conditions -> Map Label State -> Label -> SecurityLevel
level conds states b = case Map.lookup b conds of
  Just (r, ri) -> join (regLevel s r) (regOrImmLevel s ri)
  Nothing      -> bottom
  where
    s = lookup' b states
