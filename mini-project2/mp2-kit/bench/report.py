#!/usr/bin/env python3
"""Turn the CSV files of bench/collect.py into LaTeX tables and figures that
compare the rewriting techniques: baseline, value analysis, value analysis
with guard zones, address mask and in-place sandboxing. Every overhead is relative to the original program.

  tables/summary.tex            mean overhead of every technique, examples and fuzz programs
  tables/examples_static.tex    per example: guards and static overhead
  tables/examples_dynamic.tex   per example: dynamic overhead
  figures/examples_static.tex   static overhead per example, bar chart
  figures/examples_dynamic.tex  dynamic overhead per example, bar chart
  tables/ai_generated.tex       the programs of examplesAiGenerated: expected and actual guards, verdicts
  tables/fuzz.tex               verdicts, guards and overhead on the fuzz programs
  figures/fuzz_static.tex       box plot of the static overhead of the fuzz programs
  figures/fuzz_dynamic.tex      box plot of the dynamic overhead of the fuzz programs

(all under bench/results/) and bench/results/preview.tex, which shows all of
them (compiled to preview.pdf with --pdf). Include them in the report with
\\input{...}; the report needs

  \\usepackage{booktabs,pgfplots}
  \\pgfplotsset{compat=1.18}
  \\usepgfplotslibrary{statistics}      % for the box plots

Static overhead is #P'/#P. Dynamic overhead is the one of sfi-kit test and of
the reference definition (Section 4.3): the steps of P' over the steps of P,
summed over the initial states whose test passed. Means are over programs.

Usage (from mp2-kit/):  python3 bench/report.py [--pdf]
"""
import argparse
import csv
import re
import shutil
import statistics
import subprocess
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
from collect import CONFIGS, RESULTS, ROOT  # noqa: E402

TABLES = RESULTS / "tables"
FIGURES = RESULTS / "figures"

# the techniques in the order of the report: (config, name, short name, colour)
TECHNIQUES = [
    ("baseline", CONFIGS["baseline"][3], "Base.", "blue!70!black"),
    ("va", CONFIGS["va"][3], "VA", "orange!90!black"),
    ("va_gz", CONFIGS["va_gz"][3], "VA+GZ", "violet!80!black"),
    ("mask", CONFIGS["mask"][3], "Mask", "green!50!black"),
    ("inplace", CONFIGS["inplace"][3], "In-pl.", "red!60!black"),
]
KEYS = [k for k, *_ in TECHNIQUES]
# the techniques that leave some accesses unguarded (the others guard every access)
GUARDED = ["va", "va_gz", "inplace"]
SHORT = [s for _, _, s, _ in TECHNIQUES]
NAMES = [n for _, n, _, _ in TECHNIQUES]
SHORT_NAMES = ("Base. = baseline, VA = value analysis, VA+GZ = value analysis with guard zones,\n"
               "Mask = address mask, In-pl. = in-place sandboxing.")
STATIC = r"static overhead ($\#P'/\#P$)"
DYNAMIC = r"dynamic overhead (steps of $P'$ / steps of $P$)"


# ---------------------------------------------------------------- helpers

def load(suite):
    path = RESULTS / f"{suite}.csv"
    if not path.exists():
        return None
    with open(path) as fh:
        rows = list(csv.DictReader(fh))
    for r in rows:
        for k, v in r.items():
            if k not in ("suite", "program", "config", "status", "failure") and v != "":
                r[k] = float(v)
    t = {(r["program"], r["config"]): r for r in rows}
    missing = [c for c in KEYS if c not in {c for (_, c) in t}]
    if missing:
        print(f"{suite}: no results for {', '.join(missing)}; skipped", file=sys.stderr)
        return None
    return t


def programs(t):
    return sorted({p for (p, _) in t})


def ran(r):
    return r["status"] in ("ok", "FAIL")


def done(t, c):
    return [t[(p, c)] for p in programs(t) if ran(t[(p, c)])]


def tt(name):
    return r"\texttt{" + name.replace("_", r"\_") + "}"


def f2(x):
    return f"{x:.2f}"


def guarded(rows):
    acc = sum(r["accesses"] for r in rows)
    g = sum(r["guards"] for r in rows)
    return int(acc), int(g), f"{100 * g / acc:.0f}\\%"


def write(path, text):
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(text)
    print(f"wrote {path.relative_to(ROOT)}")


def table(comment, spec, header, body, footer=None, sep=4):
    lines = [f"% {line}" for line in comment.splitlines()]
    lines += [rf"\begingroup\setlength{{\tabcolsep}}{{{sep}pt}}",
              r"\begin{tabular}{" + spec + "}", r"\toprule", *header, r"\midrule",
              *(" & ".join(row) + r" \\" for row in body)]
    if footer:
        lines += [r"\midrule", *(" & ".join(row) + r" \\" for row in footer)]
    lines += [r"\bottomrule", r"\end{tabular}", r"\endgroup"]
    return "\n".join(lines) + "\n"


def group(first, last, label):
    """A header cell over columns first..last, and the rule under it."""
    return rf"\multicolumn{{{last - first + 1}}}{{c}}{{{label}}}", rf"\cmidrule(lr){{{first}-{last}}}"


def bar_chart(comment, t, field, xlabel):
    """Horizontal grouped bars: one group per program, one bar per technique."""
    progs = programs(t)
    ticks = ",".join(p.replace("_", "-") for p in progs)
    plots = [rf"\addplot[fill={color}, draw=none] coordinates {{"
             + " ".join(f"({t[(p, c)][field]:.3f},{p.replace('_', '-')})" for p in progs if ran(t[(p, c)]))
             + "};" for c, _, _, color in TECHNIQUES]
    return "\n".join([f"% {line}" for line in comment.splitlines()] + [
        r"\begin{tikzpicture}",
        r"\begin{axis}[",
        rf"  xbar=0pt, bar width=2pt, width=0.78\linewidth, height={0.5 * len(progs) + 2:.1f}cm,",
        rf"  y dir=reverse, symbolic y coords={{{ticks}}}, ytick=data,",
        r"  yticklabel style={font=\scriptsize\ttfamily}, enlarge y limits=0.03,",
        rf"  xmin=0, xlabel={{{xlabel}}}, xmajorgrids, grid style={{gray!25}},",
        r"  legend style={at={(1,1)}, anchor=north east, font=\scriptsize, draw=none, fill=white},",
        r"  legend cell align=left,",
        r"]",
        *plots,
        rf"\legend{{{','.join(NAMES)}}}",
        r"\end{axis}",
        r"\end{tikzpicture}", ""])


def box_plot(comment, values, xlabel, log=False):
    """Horizontal box plots, one per technique (whiskers: minimum and maximum)."""
    boxes = []
    for c, _, _, color in TECHNIQUES:
        xs = sorted(values[c])
        q1, med, q3 = statistics.quantiles(xs, n=4, method="inclusive")
        boxes.append(rf"\addplot[fill={color}!40, draw={color}, boxplot prepared={{"
                     rf"lower whisker={xs[0]:.3f}, lower quartile={q1:.3f}, median={med:.3f}, "
                     rf"upper quartile={q3:.3f}, upper whisker={xs[-1]:.3f}}}] coordinates {{}};")
    n = len(TECHNIQUES)
    return "\n".join([f"% {line}" for line in comment.splitlines()] + [
        r"\begin{tikzpicture}",
        r"\begin{axis}[",
        rf"  width=0.7\linewidth, height={1.1 * n + 1.5:.1f}cm, boxplot/draw direction=x,",
        rf"  ytick={{{','.join(str(i + 1) for i in range(n))}}}, yticklabels={{{','.join(NAMES)}}}, y dir=reverse,",
        rf"  xlabel={{{xlabel}}}, xmajorgrids, grid style={{gray!25}},",
        *([r"  xmode=log, log basis x=10, log ticks with fixed point,"] if log else []),
        r"]",
        *boxes,
        r"\end{axis}",
        r"\end{tikzpicture}", ""])


def expected(prog):
    """The expected outcome of a program of examplesAiGenerated under the value analysis."""
    m = re.search(r"expected \(value analysis\): check (\w+)",
                  (ROOT / "examplesAiGenerated" / f"{prog}.asm").read_text())
    return m.group(1) if m else "?"


# ---------------------------------------------------------------- examples

def examples(t):
    progs = programs(t)
    n = len(KEYS)

    body = [[tt(p), str(int(t[(p, "baseline")]["accesses"])),
             *(str(int(t[(p, c)]["guards"])) for c in GUARDED),
             *(f2(t[(p, c)]["static"]) if ran(t[(p, c)]) else "--" for c in KEYS)] for p in progs]
    footer = [["Mean", "", *([""] * len(GUARDED)),
               *(f2(statistics.mean(r["static"] for r in done(t, c))) for c in KEYS)]]
    g, gr = group(3, 2 + len(GUARDED), "guards")
    s, sr = group(3 + len(GUARDED), 2 + len(GUARDED) + n, "static overhead")
    write(TABLES / "examples_static.tex", table(
        "Per example: loads and stores, the guarded ones under the techniques\n"
        "that leave some unguarded (baseline and address mask guard every access), and the static\n"
        "overhead #P'/#P of every technique.\n" + SHORT_NAMES,
        "lr" + "r" * (len(GUARDED) + n),
        [rf" & & {g} & {s} \\", gr + sr,
         r"Example & accesses & " + " & ".join(SHORT[KEYS.index(c)] for c in GUARDED) + " & "
         + " & ".join(SHORT) + r" \\"],
        body, footer, sep=3))

    body = [[tt(p), *(f2(t[(p, c)]["dynamic"]) if ran(t[(p, c)]) else "--" for c in KEYS)] for p in progs]
    footer = [["Mean", *(f2(statistics.mean(r["dynamic"] for r in done(t, c))) for c in KEYS)]]
    d, dr = group(2, 1 + n, "dynamic overhead")
    write(TABLES / "examples_dynamic.tex", table(
        "Per example: the dynamic overhead of every technique (steps of P' over steps of P,\n"
        "summed over the passed runs).\n" + SHORT_NAMES,
        "l" + "r" * n,
        [rf" & {d} \\", dr, r"Example & " + " & ".join(SHORT) + r" \\"],
        body, footer))

    write(FIGURES / "examples_static.tex", bar_chart(
        "Static overhead per example, every technique.", t, "static", STATIC))
    write(FIGURES / "examples_dynamic.tex", bar_chart(
        "Dynamic overhead per example, every technique.", t, "dynamic", DYNAMIC))


# ---------------------------------------------------------------- examplesAiGenerated

def ai_generated(t):
    body = []
    for p in programs(t):
        v = t[(p, "va")]
        exp = expected(p)
        ok = (v["guards"] == 0) if exp == "omitted" else (v["guards"] == v["accesses"])
        verdict = "pass" if all(t[(p, c)]["status"] == "ok" for c in KEYS) else "FAIL"
        body.append([tt(p), exp, *(str(int(t[(p, c)]["guards"])) for c in KEYS),
                     "yes" if ok else "NO", verdict])
    n = len(KEYS)
    g, gr = group(3, 2 + n, "guards")
    write(TABLES / "ai_generated.tex", table(
        "Programs of examplesAiGenerated: the outcome expected under the value analysis (VA exp., from\n"
        "the test file), the guarded accesses under every technique (the baseline guards all),\n"
        "whether the value analysis kept or omitted the check as expected (VA ok), and the\n"
        "verdict of sfi-kit test (all techniques).\n"
        + SHORT_NAMES,
        "ll" + "r" * n + "ll",
        [rf" & & {g} & & \\", gr,
         r"Test & VA exp. & " + " & ".join(SHORT) + r" & VA ok & test \\"],
        body))


# ---------------------------------------------------------------- fuzz programs

def fuzz(t):
    cols, stat, dyn = {}, {}, {}
    for c in KEYS:
        rows = [t[(p, c)] for p in programs(t)]
        ok = done(t, c)
        acc, g, share = guarded(ok)
        stat[c] = [r["static"] for r in ok]
        dyn[c] = [r["dynamic"] for r in ok]
        cols[c] = [str(len(rows)), str(sum(r["status"] != "ok" for r in rows)),
                   str(int(sum(r["states"] for r in ok))), str(int(sum(r["inconclusive"] for r in ok))),
                   str(acc), str(g), share,
                   f2(statistics.mean(stat[c])), f2(statistics.mean(dyn[c])),
                   f2(statistics.median(dyn[c])), f2(max(dyn[c]))]
    names = ["programs", "programs with a failing state", "runs (initial states)", "inconclusive runs",
             "loads and stores", "\\quad with a guard", "\\quad share with a guard", "static overhead: mean",
             "dynamic overhead: mean", "dynamic overhead: median", "dynamic overhead: max"]
    write(TABLES / "fuzz.tex", table(
        "Fuzz programs: verdicts, loads and stores and those with a guard, and the overhead\n"
        "(means and median over the programs).\n" + SHORT_NAMES,
        "l" + "r" * len(KEYS),
        [" & " + " & ".join(SHORT) + r" \\"],
        [[nm, *(cols[c][i] for c in KEYS)] for i, nm in enumerate(names)]))

    write(FIGURES / "fuzz_static.tex", box_plot(
        "Static overhead of the fuzz programs, every technique\n"
        "(box: quartiles and median; whiskers: minimum and maximum).", stat, STATIC))
    write(FIGURES / "fuzz_dynamic.tex", box_plot(
        "Dynamic overhead of the fuzz programs, every technique\n"
        "(box: quartiles and median; whiskers: minimum and maximum; logarithmic axis,\n"
        "since under the address mask a run in which P ends in violation can go on for long).",
        dyn, DYNAMIC + ", log scale", log=True))


# ---------------------------------------------------------------- summary

def summary(ex, fz):
    head1, head2, rules, spec, col = [""], ["Technique"], "", "l", 2
    if ex:
        h, r = group(col, col + 1, "examples")
        head1.append(h)
        head2 += ["static", "dynamic"]
        rules += r
        spec += "rr"
        col += 2
    if fz:
        h, r = group(col, col + 3, "fuzz programs")
        head1.append(h)
        head2 += ["guarded", "static", "dynamic", "median"]
        rules += r
        spec += "rrrr"
    body = []
    for c, name in zip(KEYS, NAMES):
        row = [name]
        if ex:
            row += [f2(statistics.mean(r["static"] for r in done(ex, c))),
                    f2(statistics.mean(r["dynamic"] for r in done(ex, c)))]
        if fz:
            ok = done(fz, c)
            row += [guarded(ok)[2], f2(statistics.mean(r["static"] for r in ok)),
                    f2(statistics.mean(r["dynamic"] for r in ok)),
                    f2(statistics.median(r["dynamic"] for r in ok))]
        body.append(row)
    write(TABLES / "summary.tex", table(
        "Every technique compared with the original program: mean static and dynamic overhead\n"
        "over the examples and over the fuzz programs, the share of the fuzz programs' loads\n"
        "and stores that keep a guard, and the median dynamic overhead of the fuzz programs.",
        spec, [" & ".join(head1) + r" \\", rules, " & ".join(head2) + r" \\"], body, sep=3))


# ---------------------------------------------------------------- preview

def preview(pdf):
    parts = []
    for heading, items in [
        ("Summary", [TABLES / "summary.tex"]),
        ("Examples", [TABLES / "examples_static.tex", FIGURES / "examples_static.tex",
                      TABLES / "examples_dynamic.tex", FIGURES / "examples_dynamic.tex"]),
        ("examplesAiGenerated", [TABLES / "ai_generated.tex"]),
        ("Fuzz programs", [TABLES / "fuzz.tex", FIGURES / "fuzz_static.tex", FIGURES / "fuzz_dynamic.tex"])]:
        parts.append(rf"\section*{{{heading}}}")
        for path in items:
            if not path.exists():
                continue
            rel = path.relative_to(RESULTS).with_suffix("")
            body = rf"\input{{{rel}}}"
            if path.parent == TABLES:
                body = rf"\begin{{adjustbox}}{{max width=\linewidth}}{body}\end{{adjustbox}}"
            title = str(rel).replace("_", r"\_")
            parts += [rf"\subsection*{{\texttt{{{title}}}}}", r"\begin{center}\small", body, r"\end{center}"]
    doc = "\n".join([
        r"\documentclass{article}",
        r"\usepackage[margin=2cm]{geometry}",
        r"\usepackage{booktabs,adjustbox,pgfplots}",
        r"\pgfplotsset{compat=1.18}",
        r"\usepgfplotslibrary{statistics}",
        r"\begin{document}", *parts, r"\end{document}", ""])
    write(RESULTS / "preview.tex", doc)
    if pdf:
        for _ in range(2):
            r = subprocess.run(["pdflatex", "-interaction=nonstopmode", "-halt-on-error", "preview.tex"],
                               cwd=RESULTS, capture_output=True, text=True)
        if r.returncode != 0:
            sys.exit("pdflatex failed; see bench/results/preview.log")
        print("wrote bench/results/preview.pdf")


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--pdf", action="store_true", help="also compile preview.tex with pdflatex")
    args = ap.parse_args()
    ex, ai, fz = load("examples"), load("ai_generated"), load("fuzz")
    if not (ex or ai or fz):
        sys.exit("no results in bench/results; run bench/collect.py first")
    # the outputs are generated: start from empty folders so that no stale file is left
    for folder in (TABLES, FIGURES):
        shutil.rmtree(folder, ignore_errors=True)
    if ex:
        examples(ex)
    if ai:
        ai_generated(ai)
    if fz:
        fuzz(fz)
    if ex or fz:
        summary(ex, fz)
    preview(args.pdf)


if __name__ == "__main__":
    main()
