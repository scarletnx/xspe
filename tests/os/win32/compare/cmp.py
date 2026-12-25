#!/usr/bin/env python3
"""cmp.py OURS THEIRS: the lines of the same program that differ; "!doc" lines are left out of the comparison, but said."""
import sys, os
def load(f):
    r, g, last = {}, "", None
    for l in open(f, encoding="utf-8", errors="replace").read().replace("\r", "").split("\n"):
        if l.startswith("## "): g = l[3:] if l != "## end" else g; continue
        if l.startswith("  !doc "): r[last][1] = l[7:]; continue
        if " = " in l: last = (g, l.split(" = ", 1)[0]); r[last] = [l.split(" = ", 1)[1], None]
    return r
n = d = 0
for f in sorted(os.listdir(sys.argv[2])):
    if not f.endswith(".txt") or not os.path.exists(os.path.join(sys.argv[1], f)): continue
    a, b = load(os.path.join(sys.argv[1], f)), load(os.path.join(sys.argv[2], f))
    for k in b:
        n += 1
        if k not in a: print(f"{f[:-4]} | {k[0]} | {k[1]} | ours: (nothing) | theirs: {b[k][0]}"); d += 1
        elif a[k][0] != b[k][0]: print(f"{f[:-4]} | {k[0]} | {k[1]} | ours: {a[k][0]} | theirs: {b[k][0]}" + (f" | doc: {b[k][1]}" if b[k][1] else "")); d += 1
print(f"{n} lines compared, {d} differ")
