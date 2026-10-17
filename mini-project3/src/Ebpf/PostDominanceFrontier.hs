module Ebpf.PostDominanceFrontier
  ( CD
  , calculateCD
  , pc
  )
where

import Data.Map (Map)
import Data.Set (Set)

import Ebpf.Cfg
import Ebpf.SecurityLevel
import Ebpf.State

type CD = Map Label (Set Label)

calculateCD :: Transitions -> CD
calculateCD transitions = undefined

-- For some (Assert Jcmp Reg RegImm) we give the two security levels (from the state at the corresponding label) 
-- level :: CFG -> Map Label State -> Label -> SecurityLevel
-- level cfg states b = -- label b: if b1 comp b2 then ...
--   join b1 b2
--   where
--     (b1, b2) = ??? -- Find assertion at b, and get the SecurityLevel of the state at b ....

pc :: Transitions -> CD -> Map Label State -> Label -> SecurityLevel
pc transitions cd states n = undefined
-- THIS HERE BELOW IS WRONG AND WILL RUN FOREVER, WE NEED TO TREAT IT LIKE A FIXPOINT COMPUTATION:
-- For this example:
-- 1: if c1 goto 4     ; loop condition
-- 2: if c2 goto 4     ; break
-- 3: goto 1
-- 4: exit
-- The result is 1 → {2} and 2 → {1,3}, so 2 ∈ CD(1) and 1 ∈ CD(2). This is semantically right:

-- !!! SO WE SHOULDN'T DO IT LIKE THIS
--   foldl join consitutingPCs
--   where
--     -- level(cond_b, Γ_in(b)) ⊔ pc(b)
--     consitutingPCs = [join (level cfg states b) (pc cd states b)  | b <- CD ]
-- -- pc(n) = ⊔ { level(cond_b, Γ_in(b)) ⊔ pc(b) | b ∈ CD(n) }
