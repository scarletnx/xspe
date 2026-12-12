#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Generate a Symbian OS 6.1 E32 image (.app) and an ARM ELF32 (.elf) for N-Gage kit tests."""

import os
import struct
import sys

PROG_WORDS = [
    0xE3A04601,
    0xE3A00000, 0xEF000003, 0xE5840000,
    0xE3A00001, 0xEF000003, 0xE5840004,
    0xE3A00002, 0xEF000003, 0xE5840008,
    0xE3A00A01, 0xEF000004, 0xE584000C,
    0xE1A05000,
    0xE3A00A01, 0xE3A01002, 0xEF000008,
    0xE1A00005, 0xE3A01B02, 0xEF000009,
    0xE5840010,
    0xE3A0000F, 0xEF00000B,
    0xE3A00000, 0xE3A01000, 0xE3A02C0F, 0xEF00000A,
    0xE3A000AF, 0xE3A01000, 0xE3A020F0, 0xEF00000A,
    0xE3A00000, 0xE3A010CF, 0xE3A02C0F, 0xE38220FF, 0xEF00000A,
    0xEF000005,
    0xE59F0008, 0xE5840014,
    0xE3A00000, 0xE12FFF1E,
    0x600D600D,
]


def write_e32(path, code):
    # Standard 124-byte (0x7C) Symbian OS 6.1 E32 image header
    hdr = bytearray(0x80)
    struct.pack_into("<III", hdr, 0x00, 0x1000007A, 0x100039CE, 0x101F8C19)  # UID1, UID2, UID3
    hdr[0x10:0x14] = b"EPOC"
    struct.pack_into("<I", hdr, 0x14, 0x2000)         # iCpuIdentifier = ARMv4
    struct.pack_into("<I", hdr, 0x28, len(code))      # iCodeSize
    struct.pack_into("<I", hdr, 0x2C, len(code))      # iTextSize
    struct.pack_into("<I", hdr, 0x3C, 0)              # iEntryPoint offset
    struct.pack_into("<I", hdr, 0x40, 0x10000000)     # iCodeBase
    struct.pack_into("<I", hdr, 0x44, 0x00200000)     # iDataBase
    struct.pack_into("<I", hdr, 0x54, 0x80)           # iCodeOffset
    with open(path, "wb") as f:
        f.write(hdr)
        f.write(code)


def write_elf(path, code):
    ehdr_sz = 52
    phdr_sz = 32
    code_off = ehdr_sz + phdr_sz
    ehdr = struct.pack(
        "<4sBBBBB7sHHIIIIIHHHHHH",
        b"\x7fELF", 1, 1, 1, 0, 0, b"\x00" * 7,
        2, 40, 1, 0x10000000, ehdr_sz, 0, 0, ehdr_sz, phdr_sz, 1, 0, 0, 0,
    )
    phdr = struct.pack(
        "<IIIIIIII",
        1, code_off, 0x10000000, 0x10000000, len(code), len(code), 5, 4,
    )
    with open(path, "wb") as f:
        f.write(ehdr)
        f.write(phdr)
        f.write(code)


def main():
    if len(sys.argv) != 3:
        sys.exit("usage: mkngage.py OUT.app OUT.elf")
    os.makedirs(os.path.dirname(os.path.abspath(sys.argv[1])), exist_ok=True)
    code = b"".join(struct.pack("<I", w) for w in PROG_WORDS)
    write_e32(sys.argv[1], code)
    write_elf(sys.argv[2], code)


if __name__ == "__main__":
    main()
