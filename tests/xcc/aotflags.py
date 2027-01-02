#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""aotflags.py XCC CBCAOT FOLDER: the flags of an image of C bitcode (the header's fifth word, src/rec/aot.lisp). ctil's way to
call a host function (bit 8) changes nothing where no call has more than eight argument words, and an image with a flag that
cbcaot does not know is refused, its value in the message."""
import os
import struct
import subprocess
import sys

xcc, cbcaot, out = sys.argv[1:]
os.makedirs(out, exist_ok=True)
c, img = os.path.join(out, 'aotflags.c'), os.path.join(out, 'aotflags.img')
with open(c, 'w') as f:
    f.write('int puts(const char *);\nint kit_main(int n) { return puts("one") + n; }\n')
subprocess.run([xcc, '--native', '--exe', img, c], check=True, stdin=subprocess.DEVNULL)
with open(img, 'rb') as f:
    image = bytearray(f.read())
flags = struct.unpack_from('<Q', image, 32)[0]


def made(more):
    """cbcaot's status, object and messages for the image with the flags MORE too"""
    struct.pack_into('<Q', image, 32, flags | more)
    with open(img, 'wb') as f:
        f.write(image)
    r = subprocess.run([cbcaot, img], capture_output=True, stdin=subprocess.DEVNULL)
    return r.returncode, r.stdout, r.stderr.decode()


plain, ctils = made(0), made(256)
if plain[0] or not plain[1]:
    sys.exit(f'FAIL: the image as xcc wrote it, flags {flags:#x}: status {plain[0]}: {plain[2]}')
if ctils[:2] != plain[:2]:
    sys.exit(f'FAIL: with bit 8: status {ctils[0]}, {len(ctils[1])} bytes against {len(plain[1])}: {ctils[2]}')
for more in (1 << 9, 1 << 40):
    status, _, said = made(more)
    if status == 0 or f'flags are {flags | more:016x}' not in said.lower().replace('0x', '') or f'{more:016x}' not in said.lower():
        sys.exit(f'FAIL: the unknown flag {more:#x}: status {status}: {said}')
print('PASS: bit 8 is known, and bits 9 and 40 are refused by value')
