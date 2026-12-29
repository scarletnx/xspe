#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Compare the ST interpreter and recompiler through a self-modifying VBL handler."""
import re
import struct
import subprocess
import sys
import tempfile
from pathlib import Path


def run(kit, image, mode):
    command = [kit, '--headless', '--no-gpu', '--deterministic', '--ram', '512',
               '--frames', '300', '--frame-hash', '1', *mode, str(image)]
    output = subprocess.check_output(command, text=True, stderr=subprocess.STDOUT)
    frames = re.findall(r'frame (\d+) hash ([0-9A-F]+)', output)
    if [int(n) for n, _ in frames] != list(range(1, 301)) or len(set(h for _, h in frames)) < 2:
        raise SystemExit('expected 300 frames with changing palette\n' + output[-1200:])
    state = re.search(r'run: instructions .*', output)
    if not state:
        raise SystemExit(output[-1200:])
    print(mode or 'rec', state.group(), frames[0], frames[-1])
    if not mode:
        counts = re.search(r'code lines dropped (\d+).*\((\d+) native\)', output)
        if not counts or min(map(int, counts.groups())) == 0:
            raise SystemExit('expected native execution and code invalidation\n' + output[-1200:])
        print(counts.group())
    return frames, state.group()


# GEMDOS absolute text at $10100. Each VBL changes the immediate of the
# next MOVEQ, so reusing a stale block freezes the background colour.
text = bytes.fromhex(
    '46fc 2700 '             # move.w #$2700,sr
    '21fc 00010112 0070 '    # move.l #vbl,$70.w
    '4e72 2300 60fa '        # wait: stop #$2300 / bra.s wait
    '7001 5280 '             # vbl: moveq #1,d0 / addq.l #1,d0
    '31c0 8240 '             # move.w d0,$ffff8240.w
    '5239 00010113 '         # addq.b #1,vbl+1
    '4e73')                  # rte
with tempfile.TemporaryDirectory() as tmp:
    path = Path(tmp) / 'palette.prg'
    path.write_bytes(struct.pack('>HI20xH', 0x601A, len(text), 1) + text)
    if run(sys.argv[1], path, ['--interp']) != run(sys.argv[1], path, []):
        raise SystemExit('ST frame hashes or final CPU counters differ')

    # Reset through the low vector overlay into each high ROM mapping.
    for size, base in [(192, 0xFC0000), (256, 0xE00000)]:
        rom = Path(tmp) / 'reset.rom'
        vectors = struct.pack('>II', 0x3F0000, base + 8)
        # MOVEQ #42,D0 / MOVE.L D0,$800.w / STOP #$2700
        rom.write_bytes((vectors + bytes.fromhex('702a 21c0 0800 4e72 2700')).ljust(size * 1024, b'\0'))
        boot = subprocess.run(
            [sys.argv[1], '--headless', '--no-gpu', '--deterministic', '--ram', '4096',
             '--frames', '1', '--peek', '0x800', '--tos', str(rom)], text=True, stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
        output = boot.stdout
        if boot.returncode or 'peek 00000800 0000002A' not in output or not re.search(r'\([1-9]\d* native\)', output):
            raise SystemExit(f'failed to execute ROM at {base:x}\n{output[-1200:]}')
