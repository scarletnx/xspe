#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Generate an AmigaDOS Hunk executable (HUNK_HEADER + HUNK_CODE + HUNK_RELOC32 + HUNK_DATA) for Amiga tests."""

import os
import struct
import sys


def build_hunk():
    # Hunk 0 (CODE): 68000 code that writes DENISEID -> 030000h, triggers a Blitter fill at 020000h,
    # loads relocated pointer to Hunk 1 (Copper list) into COP1LC ($DFF080), enables 1 bitplane + DMA,
    # writes sentinel 600D600Dh at 030004h, and sleeps.
    code_words = [
        0x33F9, 0x00DF, 0xF07C, 0x0003, 0x0000,        # MOVE.W $DFF07C, $030000
        0x33FC, 0x01FF, 0x00DF, 0xF040,                # BLTCON0 = 01FFh (USED, LF=FF)
        0x33FC, 0x0000, 0x00DF, 0xF042,                # BLTCON1 = 0
        0x23FC, 0x0002, 0x0000, 0x00DF, 0xF054,        # BLTDPTH/L = 020000h
        0x33FC, 0x0024, 0x00DF, 0xF066,                # BLTDMOD = 36
        0x33FC, 0x1002, 0x00DF, 0xF058,                # BLTSIZE = 64x2 words
        # Offset 52 (word 26): MOVE.L #<Hunk1+0>, $DFF080 -> immediate 32-bit at byte offset 54!
        0x23FC, 0x0000, 0x0000, 0x00DF, 0xF080,        # COP1LC = relocated Hunk 1
        0x33FC, 0x0000, 0x00DF, 0xF088,                # COPJMP1
        0x33FC, 0x1200, 0x00DF, 0xF100,                # BPLCON0 = 1200h (1 bpl)
        0x33FC, 0x0000, 0x00DF, 0xF108,                # BPL1MOD = 0
        0x33FC, 0x83C0, 0x00DF, 0xF096,                # DMACON = SET|DMA|BPL|COP|BLT
        0x23FC, 0x600D, 0x600D, 0x0003, 0x0004,        # MOVE.L #$600D600D, $030004
        0x4E72, 0x2000,                                # STOP #$2000
        0x60FA,                                        # BRA.S -6
    ]
    if len(code_words) & 1:
        code_words.append(0x4E71)
    code_bytes = b"".join(struct.pack(">H", w) for w in code_words)
    reloc_off = 27 * 2  # byte offset of the 32-bit immediate in MOVE.L #imm, $DFF080

    # Hunk 1 (DATA): Copper list with blue sky, white bitplane, red split at line 140, green at 220
    cop_words = [
        0x00E0, 0x0002, 0x00E2, 0x0000,                # BPL1PT = 020000h
        0x0180, 0x000F, 0x0182, 0x0FFF,                # COLOR00=blue, COLOR01=white
        0x8C01, 0xFF00, 0x0180, 0x0F00,                # WAIT 140, COLOR00=red
        0xDC01, 0xFF00, 0x0180, 0x00F0,                # WAIT 220, COLOR00=green
        0xFFFF, 0xFFFE,                                # END
    ]
    data_bytes = b"".join(struct.pack(">H", w) for w in cop_words)

    out = bytearray()
    # HUNK_HEADER (03F3h), 0 resident libs, 2 hunks (first=0, last=1), sizes in longwords
    out.extend(struct.pack(">IIIIIII", 0x3F3, 0, 2, 0, 1, len(code_bytes) // 4, len(data_bytes) // 4))
    # Hunk 0: HUNK_CODE + HUNK_RELOC32 (1 reloc targeting Hunk 1 at reloc_off) + HUNK_END
    out.extend(struct.pack(">II", 0x3E9, len(code_bytes) // 4))
    out.extend(code_bytes)
    out.extend(struct.pack(">IIIII", 0x3EC, 1, 1, reloc_off, 0))
    out.extend(struct.pack(">I", 0x3F2))
    # Hunk 1: HUNK_DATA + HUNK_END
    out.extend(struct.pack(">II", 0x3EA, len(data_bytes) // 4))
    out.extend(data_bytes)
    out.extend(struct.pack(">I", 0x3F2))
    return bytes(out)


def main():
    if len(sys.argv) != 2:
        sys.exit("usage: mkamiga.py OUT.exe")
    os.makedirs(os.path.dirname(os.path.abspath(sys.argv[1])), exist_ok=True)
    with open(sys.argv[1], "wb") as f:
        f.write(build_hunk())


if __name__ == "__main__":
    main()
