# SOS mini-project 2: an SFI rewriter for micro-eBPF

The rewriter (`app/Rewrite.hs`) is built on the handed-out kit; see
`HANDOUT_README.md` for the language, the semantics and `sfi-kit`.

Requirements: GHC 9.4–9.8 and cabal. `make bench` also needs Python 3 (only
the standard library) and `pdflatex`, which it uses for the preview.

All commands are run from this folder (`mp2-kit/`).

## The rewriter

    cabal build
    cabal run sfi-rewrite -- GUARD VA IN.asm OUT.asm
    cabal run sfi-kit -- test IN.asm OUT.asm

| Technique                     | GUARD         | VA          | `sfi-kit` flag   |
|-------------------------------|---------------|-------------|------------------|
| Baseline                      | `conditional` | `none`      |                  |
| Value analysis                | `conditional` | `va`        |                  |
| Value analysis + guard zones  | `conditional` | `guardzone` | `--guard-zones`  |
| Address mask                  | `bitmask`     | `none`      |                  |
| In-place sandboxing           | `in-place`    | `none`      | `--guard-zones`  |

The techniques that rely on guard zones must be tested with `--guard-zones`.
The make targets add this flag automatically.

## Make targets

| Command                              | What it does                                                        |
|--------------------------------------|---------------------------------------------------------------------|
| `make` / `make test-all`             | rewrite and test every example in `examples/`, one line each        |
| `make test EX=fnv1a`                 | rewrite and test one example, with the full report                  |
| `make show EX=fnv1a`                 | print the rewritten example                                         |
| `make check-all`                     | check that every rewritten example is well-formed (requirement 0)   |
| `make fuzz`                          | test the rewriter on random programs (`sfi-kit fuzz`)               |
| `make trace EX=fnv1a INIT=fail.txt`  | replay one initial state on the original and the rewritten program  |
| `make bench`                         | measure all techniques and generate the report's tables and figures |
| `make bench-report`                  | regenerate the tables and figures from the existing measurements    |
| `make clean`                         | remove all generated files (`out/`, `fuzz-out/`, `bench/results/`)  |
| `make distclean`                     | `make clean`, and also remove the cabal build (`dist-newstyle/`)    |

Options are passed as variables, for example `make test-all GUARD=bitmask` or
`make fuzz VA=va PROGRAMS=200`:

| Variable   | Default               | Meaning                                    |
|------------|-----------------------|--------------------------------------------|
| `GUARD`    | `conditional`         | `conditional`, `bitmask` or `in-place`     |
| `VA`       | `none`                | `none`, `va` or `guardzone`                |
| `N`        | `1000`                | initial states per program                 |
| `SEED`     | `1`                   | random seed                                |
| `PROGRAMS` | `500`                 | number of programs for `make fuzz`         |
| `INPUTS`   | `examples/inputs.txt` | extra hand-written initial states          |
| `BENCH`    |                       | options for `bench/collect.py`             |

## Measurements (`make bench`)

`bench/collect.py` runs every technique on three suites, in parallel:

- the examples;
- the test programs in `examplesAiGenerated/`;
- 200 fuzz programs from `sfi-kit gen`.

It writes one CSV file per suite to `bench/results/`. `bench/report.py` turns
these into LaTeX tables (`bench/results/tables/`) and figures
(`bench/results/figures/`). It also writes `bench/results/preview.pdf`, which
shows all of them. The whole run takes about a minute.

`bench/results/` is not in git: run `make bench` before compiling the report.
The report's preamble needs these lines:

```latex
\usepackage{booktabs,pgfplots}
\pgfplotsset{compat=1.18}
\usepgfplotslibrary{statistics}
```

Options for `bench/collect.py`, for example `make bench BENCH="--programs 500"`:

| Option            | Meaning                                                              |
|-------------------|----------------------------------------------------------------------|
| `--configs`       | which techniques to run: `baseline`, `va`, `va_gz`, `mask`, `inplace` |
| `--suites`        | which suites to run: `examples`, `ai_generated`, `fuzz`              |
| `--programs`      | number of fuzz programs                                              |
| `--seed`          | random seed                                                          |

`python3 bench/collect.py --help` lists the other options.

## Layout

    app/Rewrite.hs             the rewriter (all techniques)
    app/Analysis.hs            the value analysis: safe accesses
    app/Analysis/              CFG, abstract domain, transfer functions, fixpoint solver
    src/MicroEbpf/             the kit; Contract.hs and Semantics.hs are extended for
                               address-mask regions and guard zones
    examples/                  the kit's example programs
    examplesAiGenerated/       test programs for the value analysis
    bench/                     measurement and report scripts
