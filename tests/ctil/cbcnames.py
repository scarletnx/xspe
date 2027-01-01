#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""The names of the runtime that the lowering writes, against those that ctil --emit-cbc knows (#6851): a name that only one
program of many calls would otherwise be found when that program is made. cbcnames.py SOURCE-TREE

Written: each PFX "name", and each ctil_name( in a string, in the C of the lowering. Known: a PRIM of cbcprim.lisp or another name of the engine's own, the
runtime's calls (rtcalls.def), what cbchost.c declares. A name with a %d or %s in it is right when one that is known fits."""
import glob
import os
import re
import sys

# no function of the runtime: the types of several values, and the program's own state and host functions
OWN = {"mv", "state", "host_"}

top = sys.argv[1]


def text(path):
    with open(os.path.join(top, path), encoding="utf-8") as f:
        return f.read()


known = set(re.findall(r"\w+", text("tools/ctil/resolute/common/rtcalls.def")))
for path in glob.glob(os.path.join(top, "tools/ctil/src/cbc*.lisp")):
    known |= set(re.findall(r'"(\w+)"', text(path)))
known |= set(re.findall(r'PFX "(\w+)', text("tools/ctil/c/cbchost.c"))) | set(re.findall(r"\bctil_\w+", text("tools/ctil/c/cbchost.c")))

written = {}
for path in sorted(glob.glob(os.path.join(top, "tools/btil/src/*.c")) + glob.glob(os.path.join(top, "tools/ctil/c/*.c"))):
    if os.path.basename(path) == "cbchost.c":
        continue
    for number, line in enumerate(text(path).splitlines(), 1):
        for name in re.findall(r'PFX\s*"([\w%]+)', line):
            written.setdefault(name, f"{os.path.relpath(path, top)}:{number}")
        for name in re.findall(r'"ctil_(\w+)\(', line):
            written.setdefault("ctil_" + name, f"{os.path.relpath(path, top)}:{number}")
if len(written) < 50:
    sys.exit(f"cbcnames: only {len(written)} names found in the lowering: does it still write them as PFX \"name\"?")

missing = []
for name, where in sorted(written.items()):
    if name in OWN:
        continue
    form = re.compile(re.escape(name).replace("%d", r"\d+").replace("%s", r"\w*"))
    if not any(form.fullmatch(k) for k in known):
        missing.append(f"{where}: {name}")
if missing:
    sys.exit("cbcnames: ctil --emit-cbc knows none of these (declare them in cbchost.c, or a PRIM in cbcprim.lisp):\n  "
             + "\n  ".join(missing))
print(f"{len(written)} names, each known")
