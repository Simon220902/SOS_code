# Abstract domains for eBPF value analysis

## What the real verifier uses

`struct bpf_reg_state` combines two domains per register:

- **Interval bounds**, kept as *both* `umin/umax` (unsigned) and `smin/smax`
  (signed) views of the same bit pattern — needed because BPF has both
  signed and unsigned compare/shift/div ops, and one interval can't serve
  both across the `2^63` wrap point.
- ...and separately, **32-bit sub-register bounds** (`u32_min/u32_max`,
  `s32_min/s32_max` — current kernel source packages these as a `cnum32`
  alongside the 64-bit `cnum64`, but the idea is the same): `ALU32` ops only
  touch the low 32 bits, so re-deriving 64-bit bounds from a stale 32-bit
  write would either be unsound or force collapsing to `⊤`; tracking both
  widths keeps precision across `B32`/`B64` ops on the same register.
- **Tnum** (`(value, mask)` bitfield) — tracks known bits regardless of
  magnitude (e.g. "even", "low byte known"); used for alignment and for
  `JSET`-style bitwise branches that bounds alone can't refine.
- **Stack**: not one flat byte array either. It's `BPF_REG_SIZE`-(8-)byte
  slots (`struct bpf_stack_state`); each slot carries a *full*
  `bpf_reg_state` for `STACK_SPILL` (a spilled register keeps its precise
  bounds/type across spill+fill, not just raw bytes), plus a per-byte
  `slot_type` tag (`STACK_INVALID`/`STACK_SPILL`/`STACK_MISC`/`STACK_ZERO`/
  ...) so it knows which bytes are uninitialized vs. known-zero vs. plain
  data vs. part of a spilled pointer. So: slot-granularity for values,
  byte-granularity for provenance. Max stack is 512 bytes (`MAX_BPF_STACK`),
  matching this project's `Mem` size.

See *"How the domains stay in sync"* below for how `r64`/`r32`/tnum are kept
consistent across widths.

Academically this matches Gershuni et al., *Simple and Precise Static
Analysis of Untrusted Linux Kernel Extensions* (PLDI 2019) — interval domain
+ bitfield domain, later adopted upstream.

## How the domains stay in sync

`r64`, `r32`, and `tnum` are not three independently-maintained facts — the
register state is a **reduced product** (standard abstract-interpretation
term: Cousot & Cousot) of an interval domain and a bitfield domain, at two
widths. After every op, a *reduction* step propagates info between them so
none goes stale. Two kinds of reduction happen:

**1. Width sync (`r64` ⟷ `r32`).** Which direction is safe depends on the
*native width* of the op that just ran — never both:

- Op is 64-bit-native (`Binary B64 ...`, `Load B64`, `Unary B64 Neg/Le/Be`):
  the 64-bit view is computed directly; the 32-bit view is then a **downward
  projection** — truncate, don't recompute: `tnum32 := trunc32(tnum64)`,
  `r32 := bounds_of(tnum32)`. Always exact/cheap: the low 32 bits of a
  64-bit fact are just... the low 32 bits.
- Op is ≤32-bit-native (`Binary B32 ...`, `Unary B32/B16 ...`, `Load
  B8/B16/B32`): the *narrow* view is computed directly; the 64-bit view is
  then an **upward zero-extension**: `tnum64 := zero_extend(tnum_narrow)`,
  `r64 := r_narrow` (same numeric interval — no scaling needed, since the
  upper bits are now provably `0`). This is sound *only* because the ISA
  defines these ops to zero the high bits — it's not a general subword
  trick.

**2. Bounds ⟷ tnum reduction**, at whichever width was native: each side is
tightened by what the other already knows, `bounds := bounds ⊓
bounds_of(tnum)` and `tnum := tnum ⊓ tnum_of(bounds)`, using
`bounds_of((v,m)) = [v, v|m]` (unknown bits: 0 for the min, 1 for the max).

### Examples

- **64-bit op → project down.** `r1 = 105` (exact). `Binary B64 Add r1 5`
  → `r1 = 110 = 0b01101110`, `tnum64` exact. Downward sync:
  `tnum32 := trunc32(tnum64)` = exact `110`, `r32 := [110,110]`. Trivial
  here only because the value is small — the point is `r32` is *read off*
  `tnum64`, never separately computed.
- **32-bit op → zero-extend up (the surprising direction).** `r1 =
  0xFFFFFFFF_00000010` (upper 32 bits all `1`, low 32 = `16`). `Binary B32
  Add r1 5`: the op only ever sees the low 32 bits, `16 + 5 = 21`, so
  `r32 := [21,21]`. Sync: `r64 := zero_extend(r32) = 0x00000000_00000015 =
  21` — the old upper-half `1`s are simply gone. **You cannot get this by
  running 64-bit interval addition on the old `r64`** (that would wrongly
  keep the high bits and give `~0xFFFFFFFF00000015`); the 32-bit result has
  to be computed first, then extended.
- **Bounds ⟷ tnum reduction.** `r1` known to be a byte: `r64 = [0,255]`,
  `tnum = (v=0b0, m=0b11111111)` (low 8 bits unknown, rest known-0).
  `Binary B64 Or r1 1`: tnum-OR forces bit 0 to known-`1`, bits 1–7 stay
  unknown → `tnum' = (v=0b00000001, m=0b11111110)`. Reduction recomputes
  bounds from that tnum: `bounds_of(tnum') = [1, 255]` — tighter than plain
  interval reasoning about `OR` could give on its own; the tnum is doing
  work the interval alone can't.

### General formula

For an op with native width `w ∈ {16, 32, 64}` (16 only for `Le`/`Be`):

```
Tw'  = tnum_transfer(op, operands)          -- op's own tnum semantics
Iw'  = interval_transfer(op, operands)      -- op's own interval semantics
Tw'' = Tw'  ⊓ tnum_of(Iw')                  -- reduction
Iw'' = Iw'  ⊓ bounds_of(Tw'')               -- reduction

if w == 64:  T32 := trunc32(Tw'');  I32 := bounds_of(T32)          -- project down
if w <= 32:  T64 := zero_extend_w(Tw'');  I64 := zero_extend_w(Iw'') -- extend up
```

The direction (`64→32` truncation vs. `≤32→64` zero-extension) is fixed by
which width the concrete instruction runs at — that's the one dependency
that actually crosses domains; everything else is a same-width reduction.

## What's relevant for our subset

Registers are plain 64-bit words and `Mem` is a flat 512-byte array. A
register has no separate "pointer" type here — `Load`/`Store` just use its
interval value as an index into `Mem` (`reg + offset`), so stack access
needs no extra domain, only integer arithmetic. No `Jset` either (see
`instructions.md`). So one domain suffices:

- **Finite intervals over machine integers**: `[lo,hi] ⊆ [0, 2^64-1]`
  (`[0, 2^32-1]` for 32-bit ops), also used as `Mem` indices. "Finite" just
  means no `±∞`: the concrete domain is already the finite set
  `{0,...,2^64-1}`, so `⊤` is itself a finite interval.
- No tnum/bitfield domain needed.
- No *tagged* pointer domain needed either — that's only required for
  `LoadMapFd`/`LoadAbs`/`LoadInd` (map values, packet data), which are
  out of scope: they address memory *outside* `Mem` whose valid bounds
  come from an external structure, not from arithmetic on the value.
- Arithmetic still wraps (mod `2^64`/`2^32`) — transfer functions must wrap
  the interval; that's an interpretation choice, not a domain choice.
- Widening/narrowing, if used at all, is purely for fixpoint speed: the
  domain is already finite, so a naive iteration terminates without it.
- Precision tradeoffs worth deciding explicitly (project.md leans toward the
  simpler side of both): one 64-bit interval per register vs. also a
  separate 32-bit interval (loses precision on `B32` ops otherwise, like the
  real verifier's split above); one interval per `Mem` slot vs. per byte
  (the real verifier's slot+byte-tag split is the middle ground — not
  required here, just context for why "single range" is a simplification).
  A single 64-bit interval, always zero-extended after a `B32` op or narrow
  `Load`, is exactly as precise as the verifier's two-domain split *for that
  one step* — the verifier only keeps a separate persistent 32-bit domain to
  avoid re-deriving "upper bits are zero" on every op in a chain of `ALU32`s,
  which is an efficiency reason, not a soundness one, so it's fine to skip.

## Sources

- Linux kernel docs, *BPF Instruction Set Architecture*:
  https://docs.kernel.org/bpf/standardization/instruction-set.html
- Linux kernel docs, *BPF Verifier*: https://docs.kernel.org/bpf/verifier.html
- Linux kernel source, `include/linux/bpf_verifier.h` (`struct
  bpf_reg_state`, `struct bpf_stack_state`, `enum bpf_stack_slot_type`):
  https://github.com/torvalds/linux/blob/master/include/linux/bpf_verifier.h
- Cilium, *BPF and XDP Reference Guide — Architecture*:
  https://docs.cilium.io/en/latest/reference-guides/bpf/architecture/
- Gershuni et al., *Simple and Precise Static Analysis of Untrusted Linux
  Kernel Extensions*, PLDI 2019.
- `.../ebpf-tools-main/src/Ebpf/Asm.hs`, `project.md`.
