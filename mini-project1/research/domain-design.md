# Making the abstract domain pluggable

Goal: write the CFG walker/fixpoint solver once, against a typeclass, so
swapping `Interval` for `Bitfield` (tnum) or a reduced product of both is a
new instance, not a rewrite.

## Two typeclasses, not one

Split lattice structure from domain-specific arithmetic — the fixpoint
solver only needs the first; `step` needs both.

```haskell
class Lattice a where
  bottom, top :: a
  join        :: a -> a -> a   -- ⊔, for merging predecessors
  leq         :: a -> a -> Bool -- ⊑, for fixpoint termination
  widen       :: a -> a -> a   -- extrapolation; default = join (domain is
  widen = join                 -- finite, see abstract-domains.md, so this
                                -- terminates without it — override to
                                -- speed up convergence)

class Lattice a => AbstractDomain a where
  constant :: BSize -> Integer -> a          -- inject a concrete literal
  aBinary  :: BSize -> BinAlu -> a -> a -> a  -- one entry point per ADT, not
  aUnary   :: BSize -> UnAlu  -> a -> a       -- one method per operator —
  aCompare :: Jcmp -> a -> a -> Abstract3     -- keeps the class small and
                                               -- mirrors Asm.hs 1:1
  refine   :: Jcmp -> a -> a -> (a, a)        -- tighten dst,src assuming a
                                               -- branch is taken/not-taken;
                                               -- optional (default: no-op)
  refine _ x y = (x, y)

data Abstract3 = ATrue | AFalse | AUnknown   -- 3-valued: JCond needs to
                                              -- know if a branch is
                                              -- provably dead
```

`aBinary`/`aUnary` take the whole `BinAlu`/`UnAlu` rather than one method
per constructor — matches `Asm.hs`'s shape directly, and a new domain only
has to pattern-match the ops it wants to handle precisely, `_ -> top` for
the rest (sound default, gets you a working plug-in fast, ponytail-style).

## State is generic in the domain, once

Registers and memory cells can be tracked by *different* domain widths (see
"First cut" below — `Word64` vs `Word8`), so `State` takes two type
parameters, not one — otherwise `regs` and `mem` would be forced to share
a single type, which is exactly the bug the width-parameterized `Interval`
was introduced to avoid:

```haskell
data State vr vm = State { regs :: Array Reg vr, mem :: Array Int vm }

step :: (AbstractDomain vr, AbstractDomain vm) => Instruction -> State vr vm -> State vr vm
```

Everything in the CFG-walking/worklist code is written against `State vr
vm` and the two typeclasses — never against a concrete `Interval` or
`Bitfield` type. Swapping either domain is changing which `vr`/`vm` you
instantiate `solve :: (AbstractDomain vr, AbstractDomain vm) => Cfg -> State
vr vm` at, nothing else. (If a project chooses to keep regs and mem in the
*same* domain — plausible for a simpler MVP, e.g. both `Interval Word64`
with mem cells just using a narrower sub-range of it — `vr` and `vm` can
still be instantiated to the same type; the two-parameter version costs
nothing when they happen to coincide, but doesn't force it.)

## First cut (what you said you're building first)

Parameterize by the stored word type instead of hardcoding `Integer`:

```haskell
newtype Interval a = Interval (a, a)
-- a = Word64 for registers ([0, 2^64-1], matches project.md's chosen ⊤ —
--     unsigned, consistent with treating the bit pattern as primarily
--     unsigned and deriving signed readings per-op, same as everywhere
--     else in these docs; NOT Int64/Int8, which are signed)
-- a = Word8  for a memory cell ([0, 2^8-1])
```

Constrain the `AbstractDomain (Interval a)` instance on `(Integral a,
FiniteBits a)` rather than plain `Num a`: `Integral` gives `toInteger`/
`fromIntegral` to move a bound in and out of `Integer`, `FiniteBits` gives
`finiteBitSize` so the wraparound modulus (`2^64` vs `2^8`) is read off
`a`'s own type instead of hardcoded per instance — one implementation
serves both `Interval Word64` and `Interval Word8`.

**But don't do the bound *arithmetic* itself in `a`.** Computing a new
`[lo,hi]` from two operand intervals needs headroom beyond `a`'s own range
to detect wraparound — a different concern from the modeled register
wrapping. E.g. `Interval [maxBound-5, maxBound] + Interval [10,10]`: the
sound `hi` is `maxBound+10`, which doesn't fit in `a` itself; computing
`hi1+hi2 :: Word64` directly lets GHC silently wrap it, and now you can't
tell "the modeled register wraps here" (true, and wanted, but it should be
a decision your code makes) from "my bound computation quietly overflowed"
(a bug). So: widen each bound to `Integer` via `toInteger` for that one
comparison/addition, check against the modulus, *then* decide whether to
wrap the interval, split it, or give up and return `top` — and convert back
to `a` only once that decision is made. `Integer` is still used, just
scoped to the inside of the transfer functions, not as the stored type.

One `AbstractDomain (Interval a)` instance definition serves both widths;
`State (Interval Word64)` for `regs` and `State (Interval Word8)` for `mem`
are then two different instantiations of the same polymorphic type — which
also means the type system now catches an accidental `Reg`/`Mem` interval
mix-up that `Interval = Interval (Integer, Integer)` couldn't.

## Plugging in a second domain later (e.g. a bitfield/tnum domain)

Write `newtype Bitfield = Bitfield (Word64, Word64)` and its own
`AbstractDomain Bitfield` instance — nothing above it changes.

To get the *combination* (what real eBPF verifiers do, see
`abstract-domains.md`'s reduced-product section) rather than a straight
swap, add one generic combinator instead of hand-writing a product domain
per pair:

```haskell
data Prod a b = Prod a b

instance (Lattice a, Lattice b) => Lattice (Prod a b) where
  bottom = Prod bottom bottom
  top    = Prod top top
  join (Prod a1 b1) (Prod a2 b2) = Prod (join a1 a2) (join b1 b2)
  leq  (Prod a1 b1) (Prod a2 b2) = leq a1 a2 && leq b1 b2

-- the cross-tightening hook from abstract-domains.md's "reduction" step:
class Lattice a => Boundable a where
  boundsHint :: a -> (Integer, Integer)     -- concretize as an interval
  fromBounds :: (Integer, Integer) -> a     -- best abstraction of one

instance (AbstractDomain a, Boundable a, AbstractDomain b, Boundable b)
      => AbstractDomain (Prod a b) where
  aBinary sz op (Prod a1 b1) (Prod a2 b2) =
    reduce (Prod (aBinary sz op a1 a2) (aBinary sz op b1 b2))
    where reduce (Prod x y) =
            Prod (x `meet` fromBounds (boundsHint y))
                 (y `meet` fromBounds (boundsHint x))
          meet = ... -- pointwise intersection, same shape as `join`
```

So a new domain plugs in two ways: standalone (`State NewDomain`), or
combined with what you already have (`State (Prod Interval NewDomain)`) by
giving it one `Boundable` instance — no change to `step`, the solver, or
the CFG code either way.

## MVP file layout

Fits into the existing skeleton (`mini-project1.cabal` library exposing
`Ebpf.Cfg` from `src/Ebpf/Cfg.hs`, `app/Main.hs` doing the dot-visualiser,
`ebpf-tools` supplying `Asm`/parsing/display). New modules go under
`src/Ebpf/Analysis/`, same namespace convention as `Ebpf.Cfg`:

```
src/Ebpf/Analysis/
  Domain.hs    -- Lattice, AbstractDomain, Abstract3 (this file's classes).
               -- Zero eBPF-specific values in here, just the interface.
  Interval.hs  -- newtype Interval + its Lattice/AbstractDomain instances.
               -- The only concrete domain for the MVP.
  State.hs     -- data State v = State { regs :: Array Reg v, mem :: Array Int v }
               -- + initial :: State v, step :: AbstractDomain v => Trans -> State v -> State v
               -- `step` pattern-matches on Ebpf.Cfg's `Trans` (NonCF/Unconditional/Assert),
               -- so it's the one place instruction dispatch and branch `refine` live.
  Solve.hs     -- the fixpoint/worklist solver: CFG -> Map Label (State v) -> Map Label (State v),
               -- generic in `v` via `Lattice v` — no domain-specific code at all.
app/
  Main.hs      -- existing dot-visualiser, untouched
  Analyze.hs   -- new: parse file -> Ebpf.Cfg.cfg -> Solve.solve @Interval -> print per-label state
test/
  Spec.hs      -- existing; add an AnalysisTest.hs (Interval domain laws: join is an
               -- upper bound, leq is a preorder, a couple of aBinary results checked
               -- against hand-computed concrete values) run through the same tasty runner
```

Cabal: add `Ebpf.Analysis.Domain`, `.Interval`, `.State`, `.Solve` to the
library's `exposed-modules`; add an `executable mini-project1-analyze`
stanza (`main-is: Analyze.hs`, same `build-depends` as the existing one);
add `test/AnalysisTest.hs` to the test-suite (either as `other-modules` or
folded into `Spec.hs`'s test tree).

Build bottom-up: `Domain` (just types, no logic to test yet) → `Interval`
(testable in isolation — no CFG needed) → `State`/`step` → `Solve` → wire
into `Analyze.hs` → run on `examples/add.asm`. Each stage is runnable/
testable before the next exists.

Deliberately deferred (not MVP): the `Prod`/`Boundable` reduced-product
plumbing above, widening beyond the default `join`, and `Call`/
`LoadMapFd`/`LoadAbs`/`LoadInd` handling in `step` (already flagged
out-of-scope in `instructions.md` — give them `error "unsupported"` for now
rather than a real transfer function).

## Why not a typeclass per operator / GADT-fancy encoding

Considered and skipped: one method per `BinAlu` constructor (11 methods
instead of 1) — more boilerplate for the same information, and every new
domain has to implement all 11 instead of pattern-matching the ones it
cares about. A single `aBinary :: BSize -> BinAlu -> ...` is the smaller
class and the smaller diff per new domain.
