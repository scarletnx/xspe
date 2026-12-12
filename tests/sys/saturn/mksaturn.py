#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Generate a raw big-endian SH-2 binary and a big-endian SH-2 ELF32 for Saturn kit tests."""

import os
import struct
import sys


def mov_l_pc(rn, disp_words):
    return 0xD000 | (rn << 8) | (disp_words & 0xFF)


def mov_w_pc(rn, disp_words):
    return 0x9000 | (rn << 8) | (disp_words & 0xFF)


def mov_imm(rn, imm8):
    return 0xE000 | (rn << 8) | (imm8 & 0xFF)


def mov_l_load(rn, rm):
    return 0x6002 | (rn << 8) | (rm << 4)


def mov_l_store(rn, rm):
    return 0x2002 | (rn << 8) | (rm << 4)


def mov_w_store(rn, rm):
    return 0x2001 | (rn << 8) | (rm << 4)


def mov_l_store_disp(rn, rm, disp4):
    return 0x1000 | (rn << 8) | (rm << 4) | (disp4 & 0xF)


def bra(disp12):
    return 0xA000 | (disp12 & 0x0FFF)


SLEEP = 0x001B
NOP = 0x0009


def build_saturn_prog():
    """Assemble a small self-contained SH-2 program at 06004000h:
    - Reads SCU VER (4) -> [06020000h]
    - Runs SH7604 DIVU (100 / 7 = 14 rem 2) -> [06020004h], [06020008h]
    - Writes VDP2 back-screen blue (#xFC00) and TVMD=#x8000 (320x224)
    - Writes a 2-command VDP1 list (Red polygon + End) to VDP1 VRAM and triggers PTMR=1
    - Stores sentinel 600D600Dh at [0602000Ch] and sleeps.
    """
    code = []
    fixups_l = []
    fixups_w = []

    def emit(w):
        code.append(w)

    def load_l(rn, name):
        fixups_l.append((len(code), rn, name))
        emit(0)

    def load_w(rn, name):
        fixups_w.append((len(code), rn, name))
        emit(0)

    load_l(10, "out")
    # [0] SCU VER
    load_l(1, "scuver")
    emit(mov_l_load(2, 1))
    emit(mov_l_store_disp(10, 2, 0))
    # [4],[8] DIVU 100 / 7
    load_l(1, "dvsr")
    emit(mov_imm(2, 7))
    emit(mov_l_store(1, 2))
    load_l(1, "dvdnt")
    emit(mov_imm(2, 100))
    emit(mov_l_store(1, 2))
    load_l(1, "dvdntl")
    emit(mov_l_load(2, 1))
    emit(mov_l_store_disp(10, 2, 1))
    load_l(1, "dvdnth")
    emit(mov_l_load(2, 1))
    emit(mov_l_store_disp(10, 2, 2))
    # VDP2 blue back screen + TVMD=8000h
    load_l(1, "v2vram")
    load_w(2, "w_blue")
    emit(mov_w_store(1, 2))
    load_l(1, "tvmd")
    load_w(2, "w_disp")
    emit(mov_w_store(1, 2))
    # VDP1 cmd 0 (Red Polygon 20..120, 20..100) + cmd 1 (End) directly in VDP1 VRAM
    load_l(1, "v1vram")
    load_l(2, "c0_w0")
    emit(mov_l_store_disp(1, 2, 0))
    load_l(2, "c0_col")
    emit(mov_l_store_disp(1, 2, 1))
    load_l(2, "c0_xy0")
    emit(mov_l_store_disp(1, 2, 3))
    load_l(2, "c0_xy1")
    emit(mov_l_store_disp(1, 2, 4))
    load_l(2, "c0_xy2")
    emit(mov_l_store_disp(1, 2, 5))
    load_l(2, "c0_xy3")
    emit(mov_l_store_disp(1, 2, 6))
    load_l(2, "c1_end")
    emit(mov_l_store_disp(1, 2, 8))
    # Trigger VDP1 PTMR = 1
    load_l(1, "ptmr")
    emit(mov_imm(2, 1))
    emit(mov_w_store(1, 2))
    # [12] sentinel 600D600Dh
    load_l(2, "good")
    emit(mov_l_store_disp(10, 2, 3))
    # spin: sleep; bra spin; nop
    emit(SLEEP)
    emit(bra(-3))
    emit(NOP)

    if len(code) & 1:
        emit(NOP)

    longs = {
        "out": 0x06020000,
        "scuver": 0x25FE00C8,
        "dvsr": 0xFFFFFF00,
        "dvdnt": 0xFFFFFF04,
        "dvdnth": 0xFFFFFF10,
        "dvdntl": 0xFFFFFF14,
        "v2vram": 0x25E00000,
        "tvmd": 0x25F80000,
        "v1vram": 0x25C00000,
        "ptmr": 0x25D00004,
        "c0_w0": 0x00040000,
        "c0_col": 0x0000801F,
        "c0_xy0": (20 << 16) | 20,
        "c0_xy1": (120 << 16) | 20,
        "c0_xy2": (120 << 16) | 100,
        "c0_xy3": (20 << 16) | 100,
        "c1_end": 0x80000000,
        "good": 0x600D600D,
    }
    words = {
        "w_blue": 0xFC00,
        "w_disp": 0x8000,
    }

    pool_off = {}
    for k, v in longs.items():
        pool_off[k] = len(code) * 2
        code.append((v >> 16) & 0xFFFF)
        code.append(v & 0xFFFF)
    for k, v in words.items():
        pool_off[k] = len(code) * 2
        code.append(v & 0xFFFF)

    for idx, rn, name in fixups_l:
        pc = idx * 2
        base = (pc + 4) & ~3
        disp = (pool_off[name] - base) // 4
        assert 0 <= disp <= 255
        code[idx] = mov_l_pc(rn, disp)
    for idx, rn, name in fixups_w:
        pc = idx * 2
        disp = (pool_off[name] - (pc + 4)) // 2
        assert 0 <= disp <= 255
        code[idx] = mov_w_pc(rn, disp)

    return b"".join(struct.pack(">H", w) for w in code)


def write_elf(path, code):
    ehdr_sz = 52
    phdr_sz = 32
    code_off = ehdr_sz + phdr_sz
    ehdr = struct.pack(
        ">4sBBBBB7sHHIIIIIHHHHHH",
        b"\x7fELF", 1, 2, 1, 0, 0, b"\x00" * 7,
        2, 42, 1, 0x06004000, ehdr_sz, 0, 0, ehdr_sz, phdr_sz, 1, 0, 0, 0,
    )
    phdr = struct.pack(
        ">IIIIIIII",
        1, code_off, 0x06004000, 0x06004000, len(code), len(code), 5, 4,
    )
    with open(path, "wb") as f:
        f.write(ehdr)
        f.write(phdr)
        f.write(code)


def main():
    if len(sys.argv) != 3:
        sys.exit("usage: mksaturn.py OUT.bin OUT.elf")
    os.makedirs(os.path.dirname(os.path.abspath(sys.argv[1])), exist_ok=True)
    code = build_saturn_prog()
    with open(sys.argv[1], "wb") as f:
        f.write(code)
    write_elf(sys.argv[2], code)


if __name__ == "__main__":
    main()
