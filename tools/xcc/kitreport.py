#!/usr/bin/env python3
"""kitreport.py: the kit's C (kit.c) compiled by xcc, clang and gcc, side by side (tools/xcc/README.md,
"The kit compile report"; the target kit_cc_report runs it on the tree's own kit.c).

    kitreport.py --kitc KIT.c --xcc XCC --cbcaot CBCAOT --clang CLANG --gcc GCC --out DIR
                 [-D NAME[=VALUE]]... [-I DIR]... [--flag FLAG]... [--label NAME]

Each compiler makes the object that links in kit.c's place: clang -O2 -c and gcc -O2 -c, with --flag's flags
(the kit's: -std=c99 -ffp-contract=off and the native ones), and xcc --native --exe then cbcaot, the two steps
of XSPE_KIT_CC=xcc. For each: the instructions it ran in user mode (perf stat -e instructions:u, the parts of
xcc's two steps added; instructions, not seconds, so that a loaded machine gives the same count), the peak
resident memory of its largest process (GNU time's %M), the seconds it took (wall, for reference only), and
the object's sizes (text, data and bss, from size -A's sections). Lower is better for each.

Writes DIR/report.csv (one row a compiler), DIR/report.md (the table, and xcc's ratio to each), DIR/report.svg
(the three measures as bars, each panel saying lower is better), and DIR/<compiler>.o. A compiler that fails
stops the report with what it said; a missing perf or GNU time is named. Nothing is kept from an earlier run.
"""
import argparse
import csv
import os
import re
import shutil
import subprocess
import sys
import time

TIME = "/usr/bin/time"


def die(msg):
    sys.exit(f"kitreport.py: {msg}")


def measured(cmd, out_dir, tag, stdout=None):
    """run CMD under perf stat and GNU time -> (instructions, peak RSS in KiB, seconds)"""
    perf_out = os.path.join(out_dir, f"{tag}.perf")
    rss_out = os.path.join(out_dir, f"{tag}.rss")
    full = [TIME, "-f", "%M", "-o", rss_out, "perf", "stat", "-x", ",", "-e", "instructions:u", "-o", perf_out,
            "--"] + cmd
    t0 = time.monotonic()
    with open(stdout, "wb") if stdout else open(os.devnull, "wb") as so:
        p = subprocess.run(full, stdout=so, stderr=subprocess.PIPE)
    took = time.monotonic() - t0
    if p.returncode != 0:
        die(f"{' '.join(cmd[:1])} ({tag}) ended with {p.returncode}:\n{p.stderr.decode(errors='replace')[-4000:]}")
    insns = None
    for line in open(perf_out, encoding="utf-8", errors="replace"):
        f = line.strip().split(",")
        if len(f) > 2 and f[2].startswith("instructions"):
            if not f[0].isdigit():
                die(f"perf counted no instructions:u for {tag} ({line.strip()}): perf_event_paranoid "
                    f"{open('/proc/sys/kernel/perf_event_paranoid').read().strip()} may forbid it")
            insns = int(f[0])
    if insns is None:
        die(f"perf stat wrote no instructions:u line for {tag} in {perf_out}")
    rss = int(open(rss_out).read().strip().splitlines()[-1])
    return insns, rss, took


def sizes(obj):
    """(text, data, bss) bytes of an object, from its sections' flags: allocated and executable is text,
    allocated with contents is data, allocated without (NOBITS) is bss"""
    p = subprocess.run(["readelf", "-S", "-W", obj], capture_output=True, text=True)
    if p.returncode != 0:
        die(f"readelf -S {obj} ended with {p.returncode}: {p.stderr}")
    text = data = bss = 0
    for line in p.stdout.splitlines():
        m = re.match(r"\s*\[\s*\d+\]\s+(\S+)\s+(\S+)\s+[0-9a-f]+\s+[0-9a-f]+\s+([0-9a-f]+)\s+[0-9a-f]+\s+(\S*)\s", line)
        if not m or "A" not in m.group(4):
            continue
        size = int(m.group(3), 16)
        if "X" in m.group(4):
            text += size
        elif m.group(2) == "NOBITS":
            bss += size
        else:
            data += size
    return text, data, bss


def svg(rows, label, path):
    """three panels side by side, a bar a compiler in each, the value over the bar"""
    panels = [("instructions:u", "instructions", 1e9, "billions"),
              ("peak RSS", "max_rss_kib", 1024, "MiB"),
              ("object text + data", "object_bytes", 1e6, "MB")]
    colors = {"xcc": "#257de0", "clang": "#f47230", "gcc": "#00b894"}
    W, H, pw, top, base = 900, 330, 280, 70, 270
    out = [f'<svg xmlns="http://www.w3.org/2000/svg" width="{W}" height="{H}" font-family="sans-serif" '
           f'font-size="12"><rect width="{W}" height="{H}" fill="white"/>',
           f'<text x="10" y="22" font-size="15">{label}: kit.c compiled by xcc (+ cbcaot), clang -O2, gcc -O2'
           f'</text>']
    for i, (title, key, div, unit) in enumerate(panels):
        x0 = 20 + i * (pw + 15)
        vals = [r[key] / div for r in rows]
        top_v = max(vals) or 1
        out.append(f'<text x="{x0}" y="{top - 22}" font-size="13">{title}, {unit} (lower is better)</text>')
        out.append(f'<line x1="{x0}" y1="{base}" x2="{x0 + pw - 10}" y2="{base}" stroke="#444"/>')
        bw = (pw - 40) / len(rows)
        for j, (r, v) in enumerate(zip(rows, vals)):
            h = (base - top) * v / top_v
            bx = x0 + 10 + j * bw
            out.append(f'<rect x="{bx:.1f}" y="{base - h:.1f}" width="{bw - 12:.1f}" height="{h:.1f}" '
                       f'fill="{colors.get(r["compiler"], "#888")}" rx="2"/>')
            out.append(f'<text x="{bx + (bw - 12) / 2:.1f}" y="{base - h - 4:.1f}" text-anchor="middle">'
                       f'{v:.3g}</text>')
            out.append(f'<text x="{bx + (bw - 12) / 2:.1f}" y="{base + 15}" text-anchor="middle">'
                       f'{r["compiler"]}</text>')
    out.append("</svg>")
    open(path, "w").write("\n".join(out) + "\n")


def main():
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("--kitc", required=True)
    ap.add_argument("--xcc", required=True)
    ap.add_argument("--cbcaot", required=True)
    ap.add_argument("--clang", required=True)
    ap.add_argument("--gcc", required=True)
    ap.add_argument("--out", required=True)
    ap.add_argument("-D", dest="defs", action="append", default=[])
    ap.add_argument("-I", dest="incs", action="append", default=[])
    ap.add_argument("--flag", action="append", default=[], help="a flag for clang and gcc (the kit's own)")
    ap.add_argument("--label", default="", help="the kit's name in the report (ps1, nx ...)")
    a = ap.parse_args()
    for tool in ("perf", "readelf"):
        if shutil.which(tool) is None:
            die(f"no {tool} on PATH: the report counts instructions with perf stat and reads sizes with readelf")
    if not os.access(TIME, os.X_OK):
        die(f"no GNU time at {TIME}: the report takes the peak memory from it")
    for name, path in (("--kitc", a.kitc), ("--xcc", a.xcc), ("--cbcaot", a.cbcaot)):
        if not os.path.isfile(path):
            die(f"{name} {path}: no such file")
    for name, path in (("--clang", a.clang), ("--gcc", a.gcc)):
        if shutil.which(path) is None:
            die(f"{name} {path}: no such program")
    os.makedirs(a.out, exist_ok=True)
    for f in os.listdir(a.out):
        if re.fullmatch(r"(xcc|clang|gcc|cbcaot)\.(o|img|perf|rss)|report\.(csv|md|svg)", f):
            os.remove(os.path.join(a.out, f))
    pre = [f"-D{d}" for d in a.defs] + [f"-I{i}" for i in a.incs]
    label = a.label or os.path.basename(os.path.dirname(os.path.abspath(a.kitc)))
    rows = []
    for cc, path in (("clang", a.clang), ("gcc", a.gcc)):
        obj = os.path.join(a.out, f"{cc}.o")
        i, rss, s = measured([path, "-O2", "-w", "-c"] + a.flag + pre + [a.kitc, "-o", obj], a.out, cc)
        rows.append({"compiler": cc, "instructions": i, "max_rss_kib": rss, "seconds": round(s, 2),
                     "object": obj})
    img, obj = os.path.join(a.out, "xcc.img"), os.path.join(a.out, "xcc.o")
    i1, r1, s1 = measured([a.xcc, "--native", "--exe", img] + [x for d in a.defs for x in ("-D", d)] +
                          [x for d in a.incs for x in ("-I", d)] + [a.kitc], a.out, "xcc")
    i2, r2, s2 = measured([a.cbcaot, img], a.out, "cbcaot", stdout=obj)
    rows.insert(0, {"compiler": "xcc", "instructions": i1 + i2, "max_rss_kib": max(r1, r2),
                    "seconds": round(s1 + s2, 2), "object": obj, "xcc_instructions": i1, "cbcaot_instructions": i2})
    for r in rows:
        r["text"], r["data"], r["bss"] = sizes(r["object"])
        r["object_bytes"] = r["text"] + r["data"]
    keys = ["compiler", "instructions", "max_rss_kib", "seconds", "text", "data", "bss", "object_bytes"]
    with open(os.path.join(a.out, "report.csv"), "w", newline="") as fp:
        w = csv.writer(fp)
        w.writerow(["kit"] + keys)
        for r in rows:
            w.writerow([label] + [r[k] for k in keys])
    x = rows[0]
    md = [f"## {label}: kit.c ({os.path.getsize(a.kitc):,} bytes) compiled three ways\n",
          "| Compiler | Instructions:u | Peak RSS | Seconds (wall, for reference) | Text | Data | Bss |",
          "| --- | ---: | ---: | ---: | ---: | ---: | ---: |"]
    for r in rows:
        md.append(f"| {r['compiler']} | {r['instructions']:,} | {r['max_rss_kib'] / 1024:.0f} MiB | {r['seconds']} | "
                  f"{r['text']:,} | {r['data']:,} | {r['bss']:,} |")
    md.append("")
    md.append(f"xcc's own steps: xcc {x['xcc_instructions']:,} and cbcaot {x['cbcaot_instructions']:,} "
              "instructions:u. Lower is better in every column; the ratios are xcc's over the other's (below 1: "
              "xcc is the smaller):\n")
    md.append("| Against | Instructions:u | Peak RSS | Text + data |")
    md.append("| --- | ---: | ---: | ---: |")
    for r in rows[1:]:
        md.append(f"| {r['compiler']} -O2 | {x['instructions'] / r['instructions']:.3f} | "
                  f"{x['max_rss_kib'] / r['max_rss_kib']:.3f} | {x['object_bytes'] / r['object_bytes']:.3f} |")
    open(os.path.join(a.out, "report.md"), "w").write("\n".join(md) + "\n")
    svg(rows, label, os.path.join(a.out, "report.svg"))
    sys.stdout.write("\n".join(md) + "\n")


if __name__ == "__main__":
    main()
