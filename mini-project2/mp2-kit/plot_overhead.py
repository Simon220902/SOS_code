#!/usr/bin/env python3
"""Compare rewriter configurations on the examples: extra instructions and
extra steps of the rewritten program, in percent of the original.

usage: python3 plot_overhead.py [N]     (N initial states per example, default 300)

Writes out/plot/overhead_<comparison>.png and prints the numbers.
"""
import re
import subprocess
import sys
from pathlib import Path

import matplotlib.pyplot as plt

N = sys.argv[1] if len(sys.argv) > 1 else "300"
OUT = Path("out")
# FOR THE IN-PLACE SANDBOX EXTENSION
PLOT = OUT / "plot"

# name -> (guard, value analysis, extra sfi-kit flags)
CONFIGS = {
    "baseline": ("conditional", "none", []),
    "bitmask": ("bitmask", "none", []),
    "value analysis": ("conditional", "va", []),
    "va + guard zones": ("conditional", "guardzone", ["--guard-zones"]),
    # FOR THE IN-PLACE SANDBOX EXTENSION
    "in-place": ("in-place", "none", ["--guard-zones"]),
}
COMPARISONS = {
    "standalone": ["baseline", "bitmask", "value analysis"],
    "guardzones": ["value analysis", "va + guard zones"],
    # FOR THE IN-PLACE SANDBOX EXTENSION
    "inplace": ["baseline", "in-place"],
}
# # ponytail: scan_zero never terminates under bitmask, so it is left out everywhere to keep the sets equal
# SKIP = {"scan_zero"}
# FOR THE IN-PLACE SANDBOX EXTENSION
# scan_zero does end under bitmask: the runs that would violate hit the step budget (inconclusive)
SKIP = set()
COLORS = ["#2a78d6", "#eb6834", "#1baf7a"]


def binary(name):
    return subprocess.run(["cabal", "-v0", "list-bin", name], capture_output=True, text=True, check=True).stdout.strip()


def measure(rw, kit, ex, guard, va, flags):
    out = OUT / f"{ex}-{guard}-{va}.asm"
    subprocess.run([rw, guard, va, f"examples/{ex}.asm", str(out)], check=True)
    log = subprocess.run([kit, "test", *flags, "-n", N, "--seed", "1", "--inputs", "examples/inputs.txt",
                          f"examples/{ex}.asm", str(out)], capture_output=True, text=True).stdout
    if "FAILED 0" not in log:
        print(f"warning: {ex} {guard}/{va} has failing states", file=sys.stderr)
    p, p2 = map(int, re.findall(r"\((\d+) instructions?", log))
    s, s2 = map(float, re.search(r"steps: original ([\d.]+), rewritten ([\d.]+)", log).groups())
    return 100 * (p2 - p) / p, 100 * (s2 - s) / s if s else 0.0


def main():
    subprocess.run(["cabal", "-v0", "build"], check=True)
    rw, kit = binary("sfi-rewrite"), binary("sfi-kit")
    # OUT.mkdir(exist_ok=True)
    # FOR THE IN-PLACE SANDBOX EXTENSION
    PLOT.mkdir(parents=True, exist_ok=True)
    examples = sorted(f.stem for f in Path("examples").glob("*.asm") if f.stem not in SKIP)
    data = {c: {ex: measure(rw, kit, ex, *CONFIGS[c]) for ex in examples} for c in CONFIGS}

    print(f"{'example':16}" + "".join(f"{c:>22}" for c in CONFIGS) + "   (% extra instructions / % extra steps)")
    for ex in examples:
        print(f"{ex:16}" + "".join(f"{d:>9.1f}% / {s:>8.1f}%" for d, s in (data[c][ex] for c in CONFIGS)))

    for title, configs in COMPARISONS.items():
        fig, axes = plt.subplots(1, 2, figsize=(12, 0.35 * len(examples) + 1.5), sharey=True)
        width = 0.8 / len(configs)
        for ax, k, label in zip(axes, (0, 1), ("extra instructions, % of original (static)", "extra steps, % of original (dynamic)")):
            for i, (c, color) in enumerate(zip(configs, COLORS)):
                ys = [y + (i - (len(configs) - 1) / 2) * width for y in range(len(examples))]
                ax.barh(ys, [data[c][ex][k] for ex in examples], height=width * 0.9, color=color, label=c)
            ax.set_yticks(range(len(examples)), examples)
            ax.invert_yaxis()
            ax.set_xlabel(label)
            ax.xaxis.set_major_formatter(lambda x, _: f"{x:g}%")
            ax.axvline(0, color="#888", linewidth=0.8)
            ax.grid(axis="x", color="#ddd", linewidth=0.6)
            ax.set_axisbelow(True)
            ax.spines[["top", "right"]].set_visible(False)
        axes[0].legend(loc="lower right", frameon=False)
        fig.suptitle(f"Overhead over the original program: {' vs '.join(configs)}")
        fig.tight_layout()
        # path = OUT / f"overhead_{title}.png"
        # FOR THE IN-PLACE SANDBOX EXTENSION
        path = PLOT / f"overhead_{title}.png"
        fig.savefig(path, dpi=150)
        print(f"wrote {path}")


if __name__ == "__main__":
    main()
