#!/usr/bin/env python3
"""Collect measurements of the rewriter configurations for the report.

Runs every rewriting technique (baseline, value analysis, value analysis with
guard zones, address mask, in-place sandboxing) on three suites and writes one CSV file per suite to bench/results/:

  examples     the kit's examples (examples/*.asm)
  ai_generated our own test programs (examplesAiGenerated/*.asm)
  fuzz         random programs from `sfi-kit gen`

For every program and configuration it rewrites the program, runs
`sfi-kit test` (the same verdicts as `sfi-kit fuzz`) and records the
verdict counts, the static and dynamic overhead, and the number of loads
and stores and of inserted guards. All configurations of a program are
tested on the same initial states (same seed).

Usage (from mp2-kit/):

  python3 bench/collect.py                      all suites, all techniques
  python3 bench/collect.py --suites fuzz --programs 500
  python3 bench/collect.py --configs baseline,va

Then run bench/report.py to turn the CSV files into tables and figures.
Only the Python standard library is needed.
"""
import argparse
import csv
import json
import os
import re
import subprocess
import sys
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent          # mp2-kit/
RESULTS = ROOT / "bench" / "results"
WORK = RESULTS / "work"

# name -> (guard, value analysis, extra sfi-kit flags, label for the report)
CONFIGS = {
    "baseline": ("conditional", "none", [],                "Baseline"),
    "va":       ("conditional", "va",   [],                "Value analysis"),
    "va_gz":    ("conditional", "guardzone", ["--guard-zones"], "Value analysis + guard zones"),
    "mask":     ("bitmask",     "none", [],                "Address mask"),
    "inplace":  ("in-place",    "none", ["--guard-zones"], "In-place sandboxing"),
}

# (program, guard) pairs that are not run: under the address mask, scan_zero does not
# end in the runs in which the original ends in violation, so every such
# state costs the full step budget of the rewritten program (the test takes
# more than ten minutes and every such run is inconclusive anyway).
SKIP = {("scan_zero", "bitmask")}

FIELDS = [
    "suite", "program", "config", "status",
    "states", "passed", "inconclusive", "failed",
    "orig_exit", "orig_error", "orig_trap", "orig_violation",
    "instrs", "instrs_rewritten", "static", "dynamic", "dynamic_max",
    "steps", "steps_rewritten", "accesses", "guards", "failure",
]

ACCESS = re.compile(r"^\s*(ldxw|stxw)\b", re.M)
GUARD = {
    # every conditional guard contains exactly one  jlt rN, r11, <stub>
    "conditional": re.compile(r"^jlt r\d+, r11, ", re.M),
    # every address-mask guard contains exactly one  and r13, r12
    "bitmask": re.compile(r"^and r13, r12$", re.M),
    # in-place sandboxing uses the conditional guard (none for accesses via r10)
    "in-place": re.compile(r"^jlt r\d+, r11, ", re.M),
}


def binary(name):
    out = subprocess.run(["cabal", "-v0", "list-bin", name], cwd=ROOT,
                         capture_output=True, text=True, check=True).stdout
    return out.strip().splitlines()[-1]


def build():
    r = subprocess.run(["cabal", "-v0", "build"], cwd=ROOT, capture_output=True, text=True)
    if r.returncode != 0:
        sys.exit("cabal build failed:\n" + r.stderr[-2000:])


def parse_test(log):
    """The numbers of an `sfi-kit test` report (None if there is none)."""
    m = re.search(r"passed (\d+), inconclusive (\d+), FAILED (\d+)", log)
    if not m:
        return None
    d = dict(zip(["passed", "inconclusive", "failed"], map(int, m.groups())))
    d["states"] = int(re.search(r"(\d+) initial states", log).group(1))
    m = re.search(r"exit (\d+), error (\d+), trap (\d+), violation (\d+) times", log)
    d.update(zip(["orig_exit", "orig_error", "orig_trap", "orig_violation"], map(int, m.groups())))
    p, p2 = map(int, re.findall(r"\((\d+) instructions?", log)[:2])
    d.update(instrs=p, instrs_rewritten=p2)
    m = re.search(r"overhead: ([\d.]+)x instructions \(static\); ([\d.]+)x steps on average, "
                  r"at most ([\d.]+)x", log)
    d.update(static=float(m.group(1)), dynamic=float(m.group(2)), dynamic_max=float(m.group(3)))
    m = re.search(r"steps: original ([\d.]+), rewritten ([\d.]+)", log)
    if m:
        d.update(steps=float(m.group(1)), steps_rewritten=float(m.group(2)))
    m = re.search(r"--- failure 1: (.*)", log)
    if m:
        d["failure"] = m.group(1).strip()
    return d


def run_one(job):
    suite, prog, config, src, test_args, rw, kit = job
    guard, va, flags, _ = CONFIGS[config]
    row = {"suite": suite, "program": prog, "config": config}
    text = src.read_text()
    row["accesses"] = len(ACCESS.findall(text))
    if (prog, guard) in SKIP:
        row["status"] = "skipped"
        return row
    out = WORK / suite / config / f"{prog}.asm"
    out.parent.mkdir(parents=True, exist_ok=True)
    r = subprocess.run([rw, guard, va, str(src), str(out)], capture_output=True, text=True)
    if r.returncode != 0:
        row.update(status="rewrite-failed", failure=r.stderr.strip()[:200])
        return row
    row["guards"] = len(GUARD[guard].findall(out.read_text()))
    log = subprocess.run([kit, "test", *flags, *test_args, str(src), str(out)],
                         capture_output=True, text=True).stdout
    (out.with_suffix(".log")).write_text(log)
    d = parse_test(log)
    if d is None:
        row.update(status="ill-formed", failure=log.strip()[:200])
        return row
    row.update(d)
    row["status"] = "ok" if d["failed"] == 0 else "FAIL"
    return row


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--suites", default="examples,ai_generated,fuzz")
    ap.add_argument("--configs", default=",".join(CONFIGS),
                    help=f"comma-separated, from: {', '.join(CONFIGS)}")
    ap.add_argument("--jobs", type=int, default=os.cpu_count() or 4)
    ap.add_argument("--seed", type=int, default=1, help="seed of the initial states and of the fuzz programs")
    ap.add_argument("--inputs", default="examples/inputs.txt", help="extra hand-written initial states")
    ap.add_argument("-n", "--states", type=int, default=1000, help="initial states per example")
    ap.add_argument("--ai-states", type=int, default=300, help="initial states per program of examplesAiGenerated")
    ap.add_argument("--ai-fuel", type=int, default=20000,
                    help="step budget of the original for examplesAiGenerated (some loop for a long time)")
    ap.add_argument("--ai-overhead", type=int, default=10)
    ap.add_argument("--programs", type=int, default=200, help="number of fuzz programs")
    ap.add_argument("--fuzz-states", type=int, default=100, help="initial states per fuzz program")
    args = ap.parse_args()

    suites = args.suites.split(",")
    configs = args.configs.split(",")
    for c in configs:
        if c not in CONFIGS:
            sys.exit(f"unknown configuration {c}; known: {', '.join(CONFIGS)}")

    build()
    rw, kit = binary("sfi-rewrite"), binary("sfi-kit")
    inputs = ["--inputs", str(ROOT / args.inputs)] if args.inputs else []

    programs = {}
    if "examples" in suites:
        programs["examples"] = (sorted((ROOT / "examples").glob("*.asm")),
                                ["-n", str(args.states), "--seed", str(args.seed), *inputs])
    if "ai_generated" in suites:
        programs["ai_generated"] = (sorted((ROOT / "examplesAiGenerated").glob("*.asm")),
                                    ["-n", str(args.ai_states), "--seed", str(args.seed),
                                     "--fuel", str(args.ai_fuel), "--overhead", str(args.ai_overhead), *inputs])
    if "fuzz" in suites:
        gen = WORK / "fuzz" / "programs"
        if gen.exists():
            for f in gen.glob("*.asm"):
                f.unlink()
        gen.mkdir(parents=True, exist_ok=True)
        subprocess.run([kit, "gen", "--seed", str(args.seed), "-n", str(args.programs), str(gen)],
                       check=True, capture_output=True)
        programs["fuzz"] = (sorted(gen.glob("*.asm"), key=lambda f: int(re.sub(r"\D", "", f.stem))),
                            ["-n", str(args.fuzz_states), "--seed", str(args.seed), *inputs])

    RESULTS.mkdir(parents=True, exist_ok=True)
    commit = subprocess.run(["git", "rev-parse", "--short", "HEAD"], cwd=ROOT,
                            capture_output=True, text=True).stdout.strip()
    for suite, (files, test_args) in programs.items():
        jobs = [(suite, f.stem, c, f, test_args, rw, kit) for f in files for c in configs]
        print(f"{suite}: {len(files)} programs x {len(configs)} configurations ...", flush=True)
        with ThreadPoolExecutor(max_workers=args.jobs) as pool:
            rows = list(pool.map(run_one, jobs))
        with open(RESULTS / f"{suite}.csv", "w", newline="") as fh:
            w = csv.DictWriter(fh, fieldnames=FIELDS)
            w.writeheader()
            w.writerows(rows)
        meta = {"commit": commit, "suite": suite, "test_args": test_args,
                "configs": {c: CONFIGS[c][:3] for c in configs}}
        (RESULTS / f"{suite}.meta.json").write_text(json.dumps(meta, indent=2))
        for c in configs:
            mine = [r for r in rows if r["config"] == c]
            bad = [r for r in mine if r["status"] not in ("ok", "skipped")]
            skipped = sum(r["status"] == "skipped" for r in mine)
            print(f"  {c:10} {len(mine) - len(bad) - skipped} ok, {len(bad)} not ok, {skipped} skipped"
                  + "".join(f"\n    {r['program']}: {r['status']} {r.get('failure', '')}" for r in bad[:5]))

    print(f"wrote {RESULTS}/*.csv; now run  python3 bench/report.py")


if __name__ == "__main__":
    main()
