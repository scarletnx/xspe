#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""elfstub.py OUT SONAME SYMBOL...: an AArch64 ELF64 shared object that only says what it exports.

What a link reads of a shared input (tools/xcc/src/main.lisp, shared-elf): the dynamic symbols, their strings and
DT_SONAME. No code, so a test needs no AArch64 toolchain."""
import struct
import sys

out, soname, *symbols = sys.argv[1:]
strs = b"\0" + soname.encode() + b"\0"
syms = bytes(24)
for symbol in symbols:
    syms += struct.pack("<IBBHQQ", len(strs), 0x12, 0, 1, 0, 0)
    strs += symbol.encode() + b"\0"
dynamic = struct.pack("<qQqQ", 14, 1, 0, 0)
off_str = 64
off_sym = off_str + (len(strs) + 7) // 8 * 8
off_dyn = off_sym + len(syms)
off_sh = off_dyn + len(dynamic)
sections = [(0, 0, 0, 0, 0), (3, off_str, len(strs), 0, 0), (11, off_sym, len(syms), 1, 24), (6, off_dyn, len(dynamic), 1, 16)]
head = b"\x7fELF\x02\x01\x01" + bytes(9)
head += struct.pack("<HHIQQQIHHHHHH", 3, 183, 1, 0, 0, off_sh, 0, 64, 56, 0, 64, len(sections), 0)
body = head + strs.ljust(off_sym - off_str, b"\0") + syms + dynamic
for kind, offset, size, link, entry in sections:
    body += struct.pack("<IIQQQQIIQQ", 0, kind, 0, 0, offset, size, link, 0, 8, entry)
open(out, "wb").write(body)
