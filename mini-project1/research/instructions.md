# eBPF instructions in `Asm.hs` — semantics & gotchas

Concrete semantics only, not the abstract interpretation. Constructors are
from `code-to-lookup-definitions-in/ebpf-tools-main/src/Ebpf/Asm.hs`.

## General gotchas

- **Wraparound is defined, not an error**: 64-/32-bit arithmetic wraps
  (two's-complement mod `2^64`/`2^32`), no trap.
- **32-bit ops zero-extend**: any `B32` ALU/unary op computes on the low 32
  bits then zeroes the upper 32 of the register — never sign-extends, never
  keeps old upper bits.
- **Signed vs. unsigned is op-dependent**: same bit pattern, meaning depends
  on the instruction (`Arsh` vs `Rsh`, `Jsgt` vs `Jgt`...). `BinAlu`'s
  `Div`/`Mod` are unsigned only — no signed variant in this AST.
- **Shift counts are masked** (`& 0x3F` for 64-bit, `& 0x1F` for 32-bit), not
  UB for large counts. E.g. `Binary B64 Lsh r1 (Imm 65)`: count is
  `65 & 0x3F = 1`, so it shifts left by 1, *not* by 65 (which in C would be
  UB, and naively would just zero the register out). Same idea at `B32`:
  shifting by `35` masks to `35 & 0x1F = 3`.
- **Div/mod by zero is defined**: `x/0 = 0`; `x%0` leaves dst unchanged
  (64-bit) or leaves the low 32 bits unchanged but still zeroes the upper 32
  (32-bit).
- **`Imm` is `Int64` but really 32-bit**: in a `B64` op the immediate is
  sign-extended 32→64 before use.
- **Alignment** isn't mandated by the ISA itself but can be enforced by the
  verifier/JIT (`BPF_F_STRICT_ALIGNMENT`, or always on archs without
  efficient unaligned access) — decide whether the analysis should also
  prove `addr mod size == 0` for `Load`/`Store`.

## Instructions

**`Binary BSize BinAlu reg regimm`** — `dst := dst OP src`; `BSize` is
`B32`/`B64` only. `Add/Sub/Mul` wrap; `Div/Mod` unsigned, by-zero as above;
`Or/And/Xor` plain bitwise; `Lsh/Rsh` logical (zero-fill), count masked;
`Arsh` sign-extending right shift (the one signed-interpretation op here);
`Mov` plain assignment, still zero-extends at `B32`.

**`Unary BSize UnAlu reg`** — `Neg` invalid at `B8`/`B16`; `Le`/`Be` invalid
at `B8`. `Neg`: two's-complement negate, wraps (`LLONG_MIN`/`INT_MIN`
negate to themselves). `Le`/`Be`: byte-swap at `B16`/`B32`/`B64`, zero-
extends at `B16`/`B32` like other sub-64-bit ops.

**`Store BSize reg (Maybe MemoryOffset) regimm`** — `*(size*)(dst+offset) :=
src`, offset `Nothing` = 0. Only the low `BSize` bytes of `src` are written.
Watch bounds against `Mem` (512B) and alignment.

**`Load BSize reg reg (Maybe MemoryOffset)`** — `dst := *(unsigned size
*)(src+offset)`, always **zero-extending** (no sign-extending load variant
exists in this AST). Same bounds/alignment caveats as `Store`.

**`LoadImm reg imm`** — `dst := imm`, full 64-bit constant, plain
assignment (no wrap/extension subtlety).

**`LoadMapFd reg imm`** — loads a map pointer (not a scalar) resolved from
`imm` as a map id. Produces a pointer type — **out of scope** for a plain
interval-over-scalars analysis.

**`LoadAbs BSize imm` / `LoadInd BSize reg imm`** — legacy packet-access
reads (implicit `dst=R0`, base `R6` packet ptr, `+reg` for indirect);
clobber `R1`-`R5`; out-of-bounds causes an **implicit exit** (hidden CFG
edge). **Out of scope** — needs a pointer domain plus special CFG handling.

**`JCond Jcmp reg regimm CodeOffset`** — always a full 64-bit compare (no
32-bit/`JMP32` variant here); offset relative to the next instruction.
`Jeq/Jne` sign-agnostic; `Jgt/Jge/Jlt/Jle` **unsigned**; `Jsgt/Jsge/Jslt/Jsle`
**signed** — same bit pattern near `2^63` compares oppositely under the two
families. `Jset` is `(dst & src) != 0`, a bitwise test a pure interval can't
refine much on (the reason the real verifier keeps a tnum alongside
intervals).

**`Jmp CodeOffset`** — unconditional relative jump.

**`Call extern`** — calls helper `HelperId`; by convention `R1`-`R5` args
(post-call value undefined), `R0` gets the return value (possibly pointer-
typed), `R6`-`R9` preserved, `R10` fixed. Sound default for a scalar
analysis: `R0, R1..R5 := ⊤` unless specific helpers are modeled.

**`Exit`** — terminates, return value `R0`. CFG sink, no successor.

## Sources

- Linux kernel docs, *BPF Instruction Set Architecture*:
  https://docs.kernel.org/bpf/standardization/instruction-set.html
- Linux kernel docs, *BPF Verifier*: https://docs.kernel.org/bpf/verifier.html
- Cilium, *BPF and XDP Reference Guide — Architecture*:
  https://docs.cilium.io/en/latest/reference-guides/bpf/architecture/
- `.../ebpf-tools-main/src/Ebpf/Asm.hs`, esp. `wellformed`, the actual
  source of truth for valid `(BSize, op)` combinations.
