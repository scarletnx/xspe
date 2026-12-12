#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Generate a minimal 679 TAP deadstart tape image for CDC Cyber 170-865 that prints 'CY865' on the 6612 console."""
import os
import struct
import sys

out_path = sys.argv[1]
os.makedirs(os.path.dirname(out_path), exist_ok=True)

# 320 12-bit words loaded at PP 0 locations 7301..7777, 0000:
# - locations 7301..7324: loop drawing "CY865" on 6612 console left screen (ch 10)
# - location 0000 (word index 319): 7300 -> after IAM ends, PP 0 resumes at P = loc[0] + 1 = 7301!
words = [0] * 320
prog = [
    0o7510,                 # 7301: DCN 10
    0o7710, 0o7000,         # 7302: FNC 7000 10 (left screen 64 chars/line)
    0o7410,                 # 7304: ACN 10
    0o2000, 0o6100, 0o7210, # 7305: LDC 6100 (X=100) ; OAN 10
    0o2000, 0o7200, 0o7210, # 7310: LDC 7200 (Y=200) ; OAN 10
    0o2000, 0o0331, 0o7210, # 7313: LDC 0331 ("CY") ; OAN 10
    0o2000, 0o4341, 0o7210, # 7316: LDC 4341 ("86") ; OAN 10
    0o2000, 0o4055, 0o7210, # 7321: LDC 4055 ("5 ") ; OAN 10
    0o7510,                 # 7324: DCN 10
    0o0100, 0o7301,         # 7325: LJM 7301 (redraw every frame)
]
for i, w in enumerate(prog):
    words[i] = w
words[319] = 0o7300

# Pack two 12-bit words into three 8-bit frames (mt679 packed mode)
frames = bytearray()
for i in range(0, len(words), 2):
    w0 = words[i] & 0o7777
    w1 = words[i + 1] & 0o7777
    frames.append((w0 >> 4) & 0xFF)
    frames.append(((w0 & 0xF) << 4) | ((w1 >> 8) & 0xF))
    frames.append(w1 & 0xFF)

# TAP record: u32 LE length + payload + u32 LE length + tape mark (0)
with open(out_path, 'wb') as f:
    f.write(struct.pack('<I', len(frames)))
    f.write(frames)
    f.write(struct.pack('<I', len(frames)))
    f.write(struct.pack('<I', 0))
