#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""wastime.py WASMTIME CASES - the cases that engine.lisp prints, as a test script (.wast) that Wasmtime runs.

A function of the module reads its operands from the memory and stores its result there, so a second module of the
script puts and gets them. A result that is the canonical NaN, where an arithmetic NaN may be any quiet one ([WASM3]
4.3.3, engine.lisp's mark N), is asked for as nan:arithmetic. The relaxed instructions (mark R), whose choices an
engine is free to make, are left out and counted."""
import re
import subprocess
import sys

QUIET = {"f32": 0x7FC00000, "f64": 0x7FF8000000000000}
GETTER = """(module
  (import "e" "m" (memory 1))
  (func (export "put") (param i32 i64 i64)
    (i64.store (local.get 0) (local.get 1)) (i64.store offset=8 (local.get 0) (local.get 2)))
  (func (export "get") (result v128) (v128.load (i32.const 48))))
"""


def result(value, lanes, mark):
    """the pattern of VALUE, the 128 bits of the result's slot"""
    if mark != "N" or lanes not in QUIET:
        return f"(v128.const i64x2 {value & (1 << 64) - 1:#x} {value >> 64:#x})"
    width = int(lanes[1:])
    # a lane that is no NaN as its bits: a float literal, exact
    out = []
    for at in range(0, 128, width):
        bits = value >> at & (1 << width) - 1
        out.append("nan:arithmetic" if bits == QUIET[lanes] else literal(bits, width))
    return f"(v128.const {lanes}x{128 // width} {' '.join(out)})"


def literal(bits, width):
    """the hexadecimal float literal of BITS"""
    fraction = 23 if width == 32 else 52
    sign = "-" if bits >> width - 1 else ""
    exponent = bits >> fraction & (1 << width - 1 - fraction) - 1
    m = bits & (1 << fraction) - 1
    bias = (1 << width - 2 - fraction) - 1
    if exponent == 2 * bias + 1:
        return f"{sign}nan:{m:#x}" if m else f"{sign}inf"
    if exponent:
        m |= 1 << fraction
    return f"{sign}{m:#x}p{max(exponent, 1) - bias - fraction}"


def main():
    wasmtime, path = sys.argv[1:]
    text = open(path).read()
    module = re.search(r'MODULE="([0-9A-Fa-f]+)"', text).group(1)
    rows = re.search(r"CASES=`\n(.*?)`;", text, re.S).group(1).strip().split("\n")
    total = int(re.search(r"main\((\d+)\);", text).group(1))
    code = "".join("\\" + module[i:i + 2] for i in range(0, len(module), 2))
    out, ran, relaxed = [f'(module $e binary "{code}")\n(register "e" $e)\n', GETTER], 0, 0
    for row in rows:
        index, _, lanes, mark, *cases = row.split(" ")
        if mark == "R":
            relaxed += len(cases)
            continue
        for case in cases:
            *words, want = case.split(",")
            for i, word in enumerate(words + ["0"]):
                value, at = int(word, 16), 16 * i if i < len(words) else 48
                out.append(f'(invoke "put" (i32.const {at}) (i64.const {value & (1 << 64) - 1:#x})'
                           f' (i64.const {value >> 64:#x}))\n')
            call = f'(invoke $e "f{index}" (i32.const 0))'
            if want == "t":
                out.append(f'(assert_trap {call} "")\n')
            else:
                out.append(f'{call}\n(assert_return (invoke "get") {result(int(want, 16), lanes, mark)})\n')
            ran += 1
    script = path.rsplit(".", 1)[0] + ".wast"
    with open(script, "w") as f:
        f.writelines(out)
    print(f"{ran} of {total} cases, {relaxed} of relaxed instructions left out")
    if ran + relaxed != total:
        sys.exit("cases are missing")
    sys.exit(subprocess.run([wasmtime, "wast", "-W", "relaxed-simd=y", script]).returncode)


if __name__ == "__main__":
    main()
