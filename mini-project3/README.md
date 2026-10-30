eBPF Flow-Sensitive Information Flow Control Fixpoint Analysis
===================
By Simon Lykke Andersen, Asbjørn Birkelund and Rasmus Kiel

How to run the program
----------------------
This command analyses an eBPF program. Everything starts Low except the registers (0-10) and
stack bytes (0-511) given as flags, which start High.
```
cabal run mini-project3 -- <EBPF_FILE> [--regs LIST] [--mem LIST]
```
`LIST` is comma separated indices or ranges, e.g. `--regs 1,2 --mem 0-7,500`.

For every label it prints the instruction, its pc level, and the registers / stack bytes that are
High. The entry state is only printed (after `--`) when it differs from the previous label's exit state.

Expectations
------------
A program can state what the analysis should find in `;;` comments, which are checked after the output:
```
;; expect-pc-high: 2 3 4      exactly these labels have a High pc (empty: none)
;; expect-high: r0 m504-511   these are High in the exit state of the last label
;; expect-low: r3 m0-7        these are Low there
```
`rN` is a register, `mA-B` (or `mA`) stack bytes. The program exits with failure if any check fails.

Examples
--------
The programs in `examples/` take their flags from a `;; run:` line.
```
make examples                 # run every example
make check                    # only show each example's expect results; fails if any fail
make run EX=pc_if_then_else   # run one example
```
