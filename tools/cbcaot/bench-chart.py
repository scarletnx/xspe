#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""bench-chart.py REPORT.csv OUT.png [LABEL=EARLIER.csv ...]: bench.cmake's report as a chart of each
program's instructions:u relative to the cc build's (the build's C compiler at -O2), on a log axis: gcc
-O2 and xcc + cbcaot, and the xcc builds of EARLIER reports beside them (a change's before); its table, in
Markdown, on stdout. Lower is better; 1 is cc."""
import csv
import sys

import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt  # noqa: E402


def read(path):
    """report rows -> {(program, build): (instructions, output)}"""
    return {(r["program"], r["build"]): (int(r["instructions_u"]), r["output"]) for r in csv.DictReader(open(path))}


def main():
    report, out = sys.argv[1], sys.argv[2]
    now = read(report)
    earlier = [(a.split("=", 1)[0], read(a.split("=", 1)[1])) for a in sys.argv[3:]]
    progs = sorted({p for p, _ in now})
    series = [(f"xcc + cbcaot ({label})", data, "xcc") for label, data in earlier]
    if any(b == "gcc" for _, b in now):
        series.insert(0, ("gcc -O2", now, "gcc"))
    series.append(("xcc + cbcaot", now, "xcc"))
    # the reference palette's categorical slots in order (validated: dataviz's validate_palette.js)
    colors = ["#257de0", "#f47230", "#00b894", "#f2a600", "#ee7fac", "#008a17"]
    fig, ax = plt.subplots(figsize=(10, 4.5))
    w = 0.8 / len(series)
    for k, (name, data, b) in enumerate(series):
        xs, ys = [], []
        for i, p in enumerate(progs):
            if (p, b) in data and (p, "cc") in now:
                xs.append(i + (k - (len(series) - 1) / 2) * w)
                ys.append(data[(p, b)][0] / now[(p, "cc")][0])
        ax.bar(xs, ys, w * 0.92, color=colors[k % len(colors)], label=name, zorder=2)
        for x, y in zip(xs, ys):
            ax.text(x, y, f"{y:.2g}", ha="center", va="bottom", fontsize=7, color="#191919")
    ax.axhline(1, color="#191919", linewidth=0.8)
    ax.set_yscale("log")
    ax.set_xticks(range(len(progs)), progs)
    ax.set_ylabel("instructions:u / cc -O2's (lower is better; 1 = cc)", color="#666666")
    ax.set_title("the same program: gcc -O2 and xcc + cbcaot against cc -O2", fontsize=10, color="#191919")
    ax.grid(axis="y", color="#e7e7e7", linewidth=0.8, zorder=0)
    for side in ("top", "right"):
        ax.spines[side].set_visible(False)
    ax.legend(frameon=False, fontsize=8)
    fig.tight_layout()
    fig.savefig(out, dpi=130)
    print("| program | cc -O2 instructions:u | " + " | ".join(n for n, _, _ in series) + " |")
    print("|---|---|" + "---|" * len(series))
    for p in progs:
        c = now[(p, "cc")][0]
        cells = [f"{data[(p, b)][0] / c:.2f}" if (p, b) in data else "-" for _, data, b in series]
        print(f"| {p} | {c:,} | " + " | ".join(cells) + " |")
    print("\nx cc -O2's instructions:u, lower is better")


main()
