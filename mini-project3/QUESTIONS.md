What is meant by "formalization" in the report part of this assignment?
Do you require we also do soundness/compleness proofs?
I.e. what level of detail is expected of "a complete formalization"?
Formal description of the analysis... abstract state, handle memory, interpret each operation...

Wrt. memory: Ok, basically what we expect... (he said that maybe we could have extended with the value-analysis)

How can we meaningfully test it?
Example programs

Shocwcase flow-sensitive!!!

Also showcasing how we implemented memory model etc.

Example programs:
- Simple aritmetic programs
- Simple memory programs...

- Simple PC program (if h then ... else ...) (loop h then ... else ...)
- More complicated PC program (nested ifs-and-loops)

- Unstructured control-flow how does that interact with the post-dominance...

AI RESPONSE:
Each file starts with a comment saying what it shows, a ;; run: line with the flags it needs (usually --regs 1, so r1 is the secret), and the expected result. Instructions are commented with their label numbers, so the jump offsets are easy to follow.

Category: Arithmetic
Files: arith_* (5)
What they show: explicit flows, a High register made Low again by overwriting, false positives like
xor r2, r1 after mov r2, r1, leaking a single bit, 32-bit and unary ops
────────────────────────────────────────
Category: Memory
Files: mem_* (9)
What they show: spilling to the stack and reloading, overwriting a secret slot, per-byte tracking
with different load sizes, stores and loads through a pointer other than r10, an address that
depends on the secret, out-of-bounds accesses, secrets on the stack at entry (--mem)
────────────────────────────────────────
Category: Simple pc
Files: pc_* (9)
What they show: if/else, if without else, both branches writing the same value (false positive),
branching on a Low value, clearing after the join, implicit flow into memory, a loop bounded by
the secret vs. a loop with a constant bound
────────────────────────────────────────
Category: Nested pc
Files: nested_* (6)
What they show: Low outer / High inner and the reverse (transitive control dependence), if inside a
loop, loop inside an if, nested loops, two-step implicit flow (if h then l=1; if l  then m=1)
────────────────────────────────────────
Category: Unstructured
Files: unstructured_* (7)
What they show: early exit vs. jumping to a shared exit, break to the loop exit vs. out of the
program, a loop entered in the middle, branch arms that merge partway through, an infinite loop
────────────────────────────────────────
Category: Misc
Files: misc_* (3)
What they show: copying h into l by counting up to it, the termination channel, dead code

Two results about post-dominance are worth having in your QUESTIONS.md:
- Branches with no join stay High. If one side of a branch exits on its own (unstructured_early_exit, unstructured_break_to_exit), nothing after the branch post-dominates it, so the pc stays High until the program ends.
- Infinite loops are invisible to the pc. A label that can never reach an exit is post-dominated by every label. So in unstructured_infinite_loop, the code after if h then loop forever gets a Low pc even though reaching it reveals h. A side effect is that the branch itself becomes control dependent on itself and gets a High pc.

The Makefile usage:
- make examples runs all of them and prints each file's expect line above its output.
- make run EX=pc_if_then_else runs one, as does make pc_if_then_else.

I also changed a few things along the way:
- Stack output as ranges: app/Analyze.hs now prints stack[0..511] instead of 512 separate numbers, which you'd otherwise get whenever the whole stack becomes High.
- simple_flow_sensitive.asm didn't parse: it ended in a comment without a trailing newline, which the parser rejects. I added the newline, and gave it and simple_branch_pc.asm a run: line.
- program1.asm and program2.asm: git shows them as deleted. I didn't touch them; they were already gone when I looked earlier in this session.