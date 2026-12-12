#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Build a BREW .MOD container and ARM ELF32 test image for kit.zeebo.arm11.hle."""

import os
import struct
import sys

WORDS = [
    0xE1A05000, 0xE3A04602, 0xE5841000,
    0xE3A064A0, 0xE5960060, 0xE5840004,
    0xE1A00005, 0xE3A01401, 0xE3811A01, 0xE3811002, 0xE2842020,
    0xE590C000, 0xE59CC008, 0xE12FFF3C,
    0xE5940020, 0xE3A01A01, 0xE590C000, 0xE59CC008, 0xE12FFF3C, 0xE5840008,
    0xE1A00005, 0xE3A01401, 0xE3811A01, 0xE3811004, 0xE2842024,
    0xE590C000, 0xE59CC008, 0xE12FFF3C, 0xE5947024,
    0xE1A00007, 0xE3A01000, 0xE3A02000, 0xE3A030FF, 0xE590C000, 0xE59CC008, 0xE12FFF3C,
    0xE1A00007, 0xE3A01001, 0xE590C000, 0xE59CC00C, 0xE12FFF3C,
    0xE1A00007, 0xE3A01028, 0xE3811828, 0xE3A02078, 0xE3822850, 0xE3A03CF8,
    0xE590C000, 0xE59CC010, 0xE12FFF3C,
    0xE1A00007, 0xE3A010A0, 0xE3811878, 0xE3A02050, 0xE3822850, 0xE3A03E7E,
    0xE590C000, 0xE59CC010, 0xE12FFF3C,
    0xE5960070, 0xE584000C, 0xE5847010, 0xE59F0024, 0xE5840014,
    0xE1A00007, 0xE590C000, 0xE59CC014, 0xE12FFF3C,
    0xE1A00005, 0xE3A01000, 0xE590C000, 0xE59CC014, 0xE12FFF3C,
    0x5A454542,
]


def build_mod(code: bytes, clsid: int = 0x0100BEEF) -> bytes:
    hdr = struct.pack("<4sIIIIIII", b"BREW", clsid, 32, len(code), 0, 0, 0, 0)
    return hdr + code


def build_elf32(code: bytes, load_addr: int = 0x00100000) -> bytes:
    ehdr_size = 52
    phdr_size = 32
    code_off = 0x100
    ehdr = struct.pack(
        "<16sHHIIIIIHHHHHH",
        b"\x7fELF\x01\x01\x01" + b"\x00" * 9,
        2,          # ET_EXEC
        40,         # EM_ARM
        1,          # EV_CURRENT
        load_addr,  # e_entry
        ehdr_size,  # e_phoff
        0,          # e_shoff
        0,          # e_flags
        ehdr_size,
        phdr_size,
        1,          # e_phnum
        0, 0, 0,
    )
    phdr = struct.pack(
        "<IIIIIIII",
        1,          # PT_LOAD
        code_off,
        load_addr,
        load_addr,
        len(code),
        len(code),
        5,          # PF_R | PF_X
        0x1000,
    )
    pad = b"\x00" * (code_off - len(ehdr) - len(phdr))
    return ehdr + phdr + pad + code


def main() -> int:
    if len(sys.argv) != 3:
        sys.stderr.write("usage: mkzeebo.py <out.mod> <out.elf>\n")
        return 1
    out_mod, out_elf = sys.argv[1], sys.argv[2]
    os.makedirs(os.path.dirname(os.path.abspath(out_mod)), exist_ok=True)
    code = b"".join(struct.pack("<I", w) for w in WORDS)
    with open(out_mod, "wb") as f:
        f.write(build_mod(code))
    with open(out_elf, "wb") as f:
        f.write(build_elf32(code))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
