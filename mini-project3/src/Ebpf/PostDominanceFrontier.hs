module Ebpf.PostDominanceFrontier
  ( CD
  , pcDependents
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

type CD = Map Label (Set Label)

type Successors = Map Label [Label]

-- The operands compared by the conditional jump at each branch label.
type Conditions = Map Label (Reg, RegImm)

-- CD(n) is the set of branch labels b that n is control dependent on, i.e.
-- b has a successor s such that n post-dominates s, but n does not strictly
-- post-dominate b.
calculateCD :: CFG -> CD
calculateCD cfg = Map.unionWith Set.union noDependencies dependencies
  where
    succs = successors cfg
    pdom = postDominators succs
    pdomOf n = Map.findWithDefault (Set.singleton n) n pdom
    strictPdomOf n = Set.delete n (pdomOf n)

    noDependencies = Map.map (const Set.empty) succs

    dependencies = Map.fromListWith Set.union
      [(n, Set.singleton b) |
         b <- Map.keys (conditions cfg),
         s <- successorsOf succs b,
         n <- Set.toList (pdomOf s `Set.difference` strictPdomOf b)]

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


-- pc(n) = ⊔ { level(b) ⊔ pc(b) | b ∈ CD(n) }
-- CD can be cyclic (in a loop, 1 ∈ CD(2) and 2 ∈ CD(1)), so recursing on pc
-- would never stop. Unfolding the recursion gives the same thing as joining
-- level(b) over every branch n transitively depends on, which we can compute
-- by a search that skips branches it has already seen.
pc :: CFG -> CD -> Map Label State -> Label -> SecurityLevel
pc cfg cd states n =
  foldr (join . level (conditions cfg) states) bottom (dependsOn cd n)

-- All branches n transitively depends on, i.e. the transitive closure CD⁺(n).
dependsOn :: CD -> Label -> Set Label
dependsOn cd n = go Set.empty (deps n)
  where
    deps l = Map.findWithDefault Set.empty l cd
    go seen todo = case Set.minView todo of
      Nothing -> seen
      Just (b, rest)
        | b `Set.member` seen -> go seen rest
        | otherwise           -> go (Set.insert b seen) (rest `Set.union` deps b)

pcDependents :: CFG -> CD -> Map Label [Label]
pcDependents cfg cd = Map.fromListWith (++)
  [(b, successorsOf succs n) | n <- Map.keys cd, b <- Set.toList (dependsOn cd n)]
  where
    succs = successors cfg

-- The security level of the condition at branch b, i.e. the join of the levels
-- of its two operands in the state at b.
level :: Conditions -> Map Label State -> Label -> SecurityLevel
level conds states b = case Map.lookup b conds of
  Just (r, ri) -> join (regLevel s r) (regOrImmLevel s ri)
  Nothing      -> bottom
  where
    s = lookup' b states
