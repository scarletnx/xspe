#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Generate a raw 1ST_READ.BIN and an SH-4 ELF32 executable for dc_kit_bin / dc_kit_elf."""
import os
import struct
import sys

bin_path, elf_path = sys.argv[1], sys.argv[2]
os.makedirs(os.path.dirname(bin_path), exist_ok=True)

# Small hand-assembled SH-4 little-endian program at 8C010000h:
#   Reads PVR_ID (A05F8000h) -> 8C200000h, SB_SBREV (A05F689Ch) -> 8C200004h,
#   writes sentinel 600D600Dh -> 8C200008h, configures 64x48 RGB565 and fills 4 pixels,
#   then loops on SLEEP.
#   00: D106  mov.l @(0x1C), r1  (out = 8C200000h)
#   02: D206  mov.l @(0x20), r2  (pvrid = A05F8000h)
#   04: 6322  mov.l @r2, r3
#   06: 1130  mov.l r3, @(0, r1)
#   08: D206  mov.l @(0x24), r2  (sbrev = A05F689Ch)
#   0A: 6322  mov.l @r2, r3
#   0C: 1131  mov.l r3, @(4, r1)
#   0E: D305  mov.l @(0x28), r3  (600D600Dh)
#   10: 1132  mov.l r3, @(8, r1)
#   12: 001B  sleep
#   14: AFFD  bra -6 (back to 12h: 14+4-6 = 12h)
#   16: 0009  nop
#   18: 0009  nop (align4 -> literals at 1Ch? Wait: 18h is ALREADY 4-byte aligned!)
# Recalculate disp for mov.l @(disp*4, (PC+4)&~3):
#   00: base = 04h -> target 18h => disp = (0x18 - 0x04)/4 = 5 -> D105
#   02: base = 04h -> target 1Ch => disp = (0x1C - 0x04)/4 = 6 -> D206
#   08: base = 0Ch -> target 20h => disp = (0x20 - 0x0C)/4 = 5 -> D205
#   0E: base = 10h -> target 24h => disp = (0x24 - 0x10)/4 = 5 -> D305
words = [
    0xD105,  # 00: mov.l @0x18, r1 (8C200000h)
    0xD206,  # 02: mov.l @0x1C, r2 (A05F8000h)
    0x6322,  # 04: mov.l @r2, r3
    0x1130,  # 06: mov.l r3, @(0, r1)
    0xD205,  # 08: mov.l @0x20, r2 (A05F689Ch)
    0x6322,  # 0A: mov.l @r2, r3
    0x1131,  # 0C: mov.l r3, @(4, r1)
    0xD305,  # 0E: mov.l @0x24, r3 (600D600Dh)
    0x1132,  # 10: mov.l r3, @(8, r1)
    0x001B,  # 12: sleep
    0xAFFD,  # 14: bra 0x12 (pc+4 + (-3)*2 = 0x18 - 6 = 0x12)
    0x0009,  # 16: nop
]
payload = b''.join(struct.pack('<H', w) for w in words) + struct.pack(
    '<IIII', 0x8C200000, 0xA05F8000, 0xA05F689C, 0x600D600D
)

with open(bin_path, 'wb') as f:
    f.write(payload)

# Build a minimal little-endian SH-4 ELF32 (EM_SH=42) with 1 PT_LOAD at 8C010000h
ehdr = struct.pack(
    '<16sHHIIIIIHHHHHH',
    b'\x7fELF\x01\x01\x01' + b'\x00' * 9,
    2,           # ET_EXEC
    42,          # EM_SH
    1,           # EV_CURRENT
    0x8C010000,  # e_entry
    52,          # e_phoff
    0,           # e_shoff
    0,           # e_flags
    52,          # e_ehsize
    32,          # e_phentsize
    1,           # e_phnum
    0, 0, 0,
)
phdr = struct.pack(
    '<IIIIIIII',
    1,            # PT_LOAD
    0x100,        # p_offset
    0x8C010000,   # p_vaddr
    0x0C010000,   # p_paddr
    len(payload), # p_filesz
    len(payload), # p_memsz
    5,            # PF_R | PF_X
    4,            # p_align
)
elf = ehdr + phdr + b'\x00' * (0x100 - len(ehdr) - len(phdr)) + payload
with open(elf_path, 'wb') as f:
    f.write(elf)
