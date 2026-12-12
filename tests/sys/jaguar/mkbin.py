#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Generate a synthetic Atari Jaguar Cartridge ROM (.j64) for jaguar_kit end-to-end testing.

Maps MC68000 code at Cart ROM $802000 (header entry at +$404):
  - Installs VI VBlank ISR at vector $40 ($000100) -> $802200
  - Runs Tom Blitter fills for CRY16 Red ($030000) and RGB16 Green ($031000) 16x16 bitmaps
  - Builds Tom Object Processor shadow list ($021000) with Branch + 2 Bitmaps + Stop
  - Configures OLP, BG, VMODE (CRY16 + VARMOD), VI, INT1, and enters STOP #$2000 loop
"""

import os
import struct
import sys


MAIN_WORDS = [
    # Install VI VBlank ISR ($802200) at vector $40 ($000100)
    0x23FC, 0x0080, 0x2200, 0x0000, 0x0100,
    # Clear VBlank counter at $010000, write sentinels at $010004/$010008
    0x23FC, 0x0000, 0x0000, 0x0001, 0x0000,
    0x23FC, 0x4A41, 0x4731, 0x0001, 0x0004,
    0x23FC, 0x600D, 0x600D, 0x0001, 0x0008,
    # Copy shadow OP list from Cart ROM $802400 -> DRAM $021000 (12 longwords)
    0x41F9, 0x0080, 0x2400,
    0x43F9, 0x0002, 0x1000,
    0x700B,
    0x22D8,
    0x51C8, 0xFFFC,
    # Blitter fill 1: $030000 (16x16 CRY16 Red #xF0FE)
    0x23FC, 0x0003, 0x0000, 0x00F0, 0x2200,
    0x23FC, 0x0000, 0x2020, 0x00F0, 0x2204,
    0x23FC, 0x0000, 0x0000, 0x00F0, 0x220C,
    0x23FC, 0xF0FE, 0xF0FE, 0x00F0, 0x226C,
    0x23FC, 0x0010, 0x0010, 0x00F0, 0x223C,
    0x23FC, 0x0001, 0x0000, 0x00F0, 0x2238,
    # Blitter fill 2: $031000 (16x16 RGB16 Green #x003F)
    0x23FC, 0x0003, 0x1000, 0x00F0, 0x2200,
    0x23FC, 0x0000, 0x0000, 0x00F0, 0x220C,
    0x23FC, 0x003F, 0x003F, 0x00F0, 0x226C,
    0x23FC, 0x0010, 0x0010, 0x00F0, 0x223C,
    0x23FC, 0x0001, 0x0000, 0x00F0, 0x2238,
    # Copy shadow OP list $021000 -> active $020000 (12 longwords)
    0x41F9, 0x0002, 0x1000,
    0x43F9, 0x0002, 0x0000,
    0x700B,
    0x22D8,
    0x51C8, 0xFFFC,
    # Configure Tom OLP, BG, VMODE, VI, INT1
    0x33FC, 0x0000, 0x00F0, 0x0020,
    0x33FC, 0x0002, 0x00F0, 0x0022,
    0x33FC, 0x0040, 0x00F0, 0x0058,
    0x33FC, 0x0101, 0x00F0, 0x0028,
    0x33FC, 0x01F8, 0x00F0, 0x004E,
    0x33FC, 0x0101, 0x00F0, 0x00E0,
    # Idle loop waiting for VI IRQs
    0x4E72, 0x2000,
    0x60FA,
]

ISR_WORDS = [
    0x48E7, 0x80C0,
    0x52B9, 0x0001, 0x0000,
    0x41F9, 0x0002, 0x1000,
    0x43F9, 0x0002, 0x0000,
    0x700B,
    0x22D8,
    0x51C8, 0xFFFC,
    0x33FC, 0x0101, 0x00F0, 0x00E0,
    0x33FC, 0x0000, 0x00F0, 0x00E2,
    0x4CDF, 0x0301,
    0x4E73,
]

OP_SHADOW_LONGS = [
    0x00000040, 0x05008103,  # Branch (VC < 32 -> $020028)
    0x03000040, 0x03040100,  # Bitmap 1 ($030000, h=16, ypos=32 -> $020018)
    0x00000000, 0x4010C010,  # x=16, 16bpp, pitch=1, dw=4, iw=4
    0x03100040, 0x05040100,  # Bitmap 2 ($031000, h=16, ypos=32 -> $020028)
    0x00000000, 0x4010C030,  # x=48, 16bpp, pitch=1, dw=4, iw=4
    0x00000000, 0x00000004,  # Stop Object
]


def build_cart():
    buf = bytearray(0x4000)
    # Jaguar Cartridge ROM header at +$400: bus width = 32-bit, start addr = $00802000
    struct.pack_into(">II", buf, 0x0400, 0x04040404, 0x00802000)
    for i, w in enumerate(MAIN_WORDS):
        struct.pack_into(">H", buf, 0x2000 + i * 2, w)
    for i, w in enumerate(ISR_WORDS):
        struct.pack_into(">H", buf, 0x2200 + i * 2, w)
    for i, l in enumerate(OP_SHADOW_LONGS):
        struct.pack_into(">I", buf, 0x2400 + i * 4, l)
    return bytes(buf)


def main():
    if len(sys.argv) != 2:
        sys.exit("usage: mkbin.py OUT.j64")
    out = sys.argv[1]
    os.makedirs(os.path.dirname(os.path.abspath(out)), exist_ok=True)
    with open(out, "wb") as f:
        f.write(build_cart())


if __name__ == "__main__":
    main()
