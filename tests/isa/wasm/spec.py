#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""The W3C test suite as the one binary script that spec.lisp runs: spec.py WASM-TOOLS OUT ROOT WAST...

wasm-tools turns each script (.wast) into JSON and binary modules (json-from-wast). A record is little-endian
32-bit words: the command, its line, its payload's length in bytes, then the payload, padded to a word.
  0 file       its name
  1 module     its number in the file, 1 when no later command needs an earlier module (the store may be emptied), the binary
               module
  2 invalid, 3 malformed, 4 unlinkable    the module that must be refused
  5 uninstantiable  the trap, the module
  6 register   the module's number, the name
  7 invoke, 8 get   the module's number, what is expected (0 nothing, 1 results, 2 a trap), the trap, the field's
               length, the arguments' and the results' numbers, the field, padded; an argument is four words;
               a result the number of its alternatives, each the width of its lanes, its four words and its four
               lanes' classes: 0 the bits, 1 a canonical NaN, 2 an arithmetic one, 3 any reference
  9 skip       what of the script has no binary form here: 0 a text module, 1 an exception, 2 a value of the
               reference types past funcref and externref, 3 a module definition or instance
"""
import concurrent.futures
import json
import os
import struct
import subprocess
import sys
import tempfile

# a trap's kind: the ISA's (src/isa/wasm/state.lisp) and the runner's 32 (src/sys/wasm/run.lisp)
TRAPS = {"unreachable": 2, "integer divide by zero": 3, "integer overflow": 4, "invalid conversion to integer": 5,
         "out of bounds memory access": 6, "out of bounds table access": 6, "undefined element": 6,
         "unaligned atomic": 7, "expected shared memory": 18, "call stack exhausted": 8,
         "uninitialized element": 9, "uninitialized element 2": 9, "null function reference": 9,
         "indirect call type mismatch": 32}
WIDTH = {"i8": 8, "i16": 16, "i32": 32, "i64": 64, "f32": 32, "f64": 64}
NAN = {"nan:canonical": 1, "nan:arithmetic": 2}


class Skip(Exception):
    pass


def value(v):
    """a value: its lanes' width, its 128 bits as four words, its lanes' classes"""
    kind, x = v["type"], v.get("value")
    if kind in ("funcref", "externref"):
        # the host's reference N is N + 1, null 0; a function's is any
        if x is None:
            return 32, [0] * 4, [3, 0, 0, 0]
        return 32, [0 if x == "null" else int(x) + 1, 0, 0, 0], [0] * 4
    if kind in ("nullfuncref", "nullexternref", "refnull"):
        return 32, [0] * 4, [0] * 4
    lanes = x if kind == "v128" else [x]
    width = WIDTH.get(v["lane_type"] if kind == "v128" else kind)
    if width is None:
        raise Skip(2)
    bits = sum(0 if y in NAN else (int(y) & (1 << width) - 1) << i * width for i, y in enumerate(lanes))
    classes = [NAN.get(y, 0) for y in lanes] if width >= 32 else []
    return width, [bits >> 32 * i & 0xFFFFFFFF for i in range(4)], (classes + [0] * 4)[:4]


def pad(b):
    return b + bytes(-len(b) % 4)


def words(*w):
    return struct.pack("<%dI" % len(w), *w)


def action(a, module, expect, trap, results):
    field = a["field"].encode()
    args = a.get("args", [])
    out = words(module, expect, trap, len(field), len(args), len(results)) + pad(field)
    for v in args:
        out += words(*value(v)[1])
    for v in results:
        alternatives = v["values"] if v["type"] == "either" else [v]
        out += words(len(alternatives))
        for x in alternatives:
            width, bits, classes = value(x)
            out += words(width, *bits, *classes)
    return {"invoke": 7, "get": 8}[a["type"]], out


def convert(tool, wast, root):
    with tempfile.TemporaryDirectory() as tmp:
        subprocess.run([tool, "json-from-wast", wast, "--wasm-dir", tmp, "-o", tmp + "/s.json"], check=True)
        out, names, last, count = [], {}, 0, 0

        def put(op, line, payload):
            out.append(words(op, line, len(payload)) + pad(payload))

        def read(c):
            name = c.get("binary_filename", c["filename"])
            if not name.endswith(".wasm"):
                raise Skip(0)
            with open(os.path.join(tmp, name), "rb") as f:
                return f.read()

        def named(name):
            if name is not None and name not in names:
                raise Skip(3)
            return last if name is None else names[name]

        put(0, 0, os.path.relpath(wast, root).encode())
        with open(tmp + "/s.json") as f:
            commands = json.load(f)["commands"]
        # the modules named after each command: one that is, or any registered one, stays
        later = [set() for _ in commands]
        for i in range(len(commands) - 1, 0, -1):
            c = commands[i]
            used = {c.get("name")} if c["type"] == "register" else {c.get("action", {}).get("module")}
            later[i - 1] = later[i] | used - {None}
        registered = False
        for i, c in enumerate(commands):
            registered = registered or c["type"] == "register"
            alone = int(not registered and not later[i] & names.keys())
            kind, line = c["type"], c["line"]
            try:
                if kind == "module":
                    last, count = count, count + 1
                    if "name" in c:
                        names[c["name"]] = last
                    put(1, line, words(last, alone) + read(c))
                elif kind in ("assert_invalid", "assert_malformed", "assert_unlinkable"):
                    put({"assert_invalid": 2, "assert_malformed": 3, "assert_unlinkable": 4}[kind], line, read(c))
                elif kind == "assert_uninstantiable":
                    put(5, line, words(TRAPS[c["text"]]) + read(c))
                elif kind == "register":
                    put(6, line, words(named(c.get("name"))) + c["as"].encode())
                elif kind in ("assert_return", "action", "assert_trap", "assert_exhaustion"):
                    a = c["action"]
                    module = named(a.get("module"))
                    trap = 0
                    if "text" in c:
                        if c["text"] not in TRAPS:
                            raise Skip(2)
                        trap = TRAPS[c["text"]]
                    expect = 0 if kind == "action" else 1 if kind == "assert_return" else 2
                    op, payload = action(a, module, expect, trap, c.get("expected", []))
                    put(op, line, payload)
                elif kind == "assert_exception":
                    raise Skip(1)
                elif kind in ("module_definition", "module_instance"):
                    raise Skip(3)
                else:
                    raise ValueError("%s:%d: %s" % (wast, line, kind))
            except Skip as why:
                put(9, line, words(why.args[0]))
        return b"".join(out)


def main():
    tool, target, root, *scripts = sys.argv[1:]
    scripts.sort()
    with concurrent.futures.ThreadPoolExecutor(6) as pool:
        parts = list(pool.map(lambda w: convert(tool, w, root), scripts))
    with open(target, "wb") as f:
        f.write(b"".join(parts))


main()
