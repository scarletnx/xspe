#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Compare the Amiga interpreter and recompiler on SMC, Blitter DMA, Kickstart ROM, and CIA-A OVL toggles."""
import re
import struct
import subprocess
import sys
import tempfile
from pathlib import Path


def run_frames(kit, image, mode):
    command = [kit, '--headless', '--no-gpu', '--deterministic',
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


def build_smc_image():
    # Raw 68000 binary loaded at $010000. Each VERTB modifies its own MOVEQ
    # (CPU SMC on line $0100) and runs the Agnus Blitter to overwrite a second
    # routine on line $0102 (Blitter DMA SMC), combining both into COLOR00.
    img = bytearray(0x310)
    setup = bytes.fromhex(
        '46fc 2700 '                # move.w #$2700,sr
        '21fc 00010060 006c '       # move.l #$010060,$6c.w (Level-3 VERTB)
        '33fc c020 00dff09a '       # move.w #$c020,$dff09a (INTENA: SET|INTEN|VERTB)
        '33fc 8040 00dff096 '       # move.w #$8040,$dff096 (DMACON: SET|BLTEN)
        '4e72 2000 '                # wait: stop #$2000
        '60fa')                     # bra.s wait
    vbl = bytes.fromhex(
        '33fc 0020 00dff09c '       # move.w #$0020,$dff09c (clear VERTB)
        '7001 5280 5480 d040 '      # moveq #1,d0 / addq.l #1,d0 / addq.l #2,d0 / add.w d0,d0
        '4eb9 00010200 '            # jsr $010200.l
        'd041 '                     # add.w d1,d0
        '33c0 00dff180 '            # move.w d0,$dff180 (COLOR00)
        '5239 00010069 '            # addq.b #1,$010069 (CPU SMC)
        '5239 00010301 '            # addq.b #1,$010301 (advance Blitter template)
        '33fc 09f0 00dff040 '       # BLTCON0 = USEA|USED, LF=F0 (D=A)
        '33fc 0000 00dff042 '       # BLTCON1 = 0
        '33fc ffff 00dff044 '       # BLTAFWM = $FFFF
        '33fc ffff 00dff046 '       # BLTALWM = $FFFF
        '23fc 00010300 00dff050 '   # BLTAPT = $010300
        '23fc 00010200 00dff054 '   # BLTDPT = $010200
        '33fc 0000 00dff064 '       # BLTAMOD = 0
        '33fc 0000 00dff066 '       # BLTDMOD = 0
        '33fc 0041 00dff058 '       # BLTSIZE = 1 row x 1 word (Blitter DMA SMC)
        '4e73')                     # rte
    blitted = bytes.fromhex(
        '7201 5281 d241 4e75')      # moveq #1,d1 / addq.l #1,d1 / add.w d1,d1 / rts
    template = bytes.fromhex('7201')
    img[0x000:0x000 + len(setup)] = setup
    img[0x060:0x060 + len(vbl)] = vbl
    img[0x200:0x200 + len(blitted)] = blitted
    img[0x300:0x300 + len(template)] = template
    return bytes(img)


def build_kickstart(size_kib):
    # Synthetic Kickstart ROM booting inside the $000000..$03FFFF CIA-A OVL
    # overlay, jumping to $F80020, installing a different subroutine in Chip
    # RAM at $000200 beneath the overlay, and toggling CIA-A OVL 1 -> 0 -> 1 -> 0
    # while calling $000200 each time.
    rom = bytearray(size_kib * 1024)
    vectors = struct.pack('>II', 0x07F000, 0x000008)
    boot_ovl = bytes.fromhex(
        '7001 5880 5a80 '           # moveq #1,d0 / addq.l #4,d0 / addq.l #5,d0 (d0=10)
        '4ef9 00f80020')            # jmp $00f80020.l
    high_rom = bytes.fromhex(
        '5e80 '                     # addq.l #7,d0 (d0=$11)
        '23c0 00040000 '            # move.l d0,$040000
        '23fc 72555281 00000200 '   # Chip RAM $0200: moveq #$55,d1 / addq.l #1,d1 (d1=$56)
        '23fc 4e754e71 00000204 '   # Chip RAM $0204: rts / nop
        '4eb8 0200 '                # jsr $0200.w (OVL=1 -> ROM sub -> $12)
        '23c1 00040004 '            # move.l d1,$040004
        '13fc 0000 00bfe001 '       # move.b #0,$bfe001 (OVL: 1 -> 0)
        '4eb8 0200 '                # jsr $0200.w (OVL=0 -> Chip RAM sub -> $56)
        '23c1 00040008 '            # move.l d1,$040008
        '13fc 0001 00bfe001 '       # move.b #1,$bfe001 (OVL: 0 -> 1)
        '4eb8 0200 '                # jsr $0200.w (OVL=1 -> ROM sub -> $12)
        '23c1 0004000c '            # move.l d1,$04000c
        '13fc 0000 00bfe001 '       # move.b #0,$bfe001 (OVL: 1 -> 0)
        '4e72 2700')                # stop #$2700
    rom_sub = bytes.fromhex(
        '7211 5281 4e75')           # moveq #$11,d1 / addq.l #1,d1 / rts (d1=$12)
    rom[0x000:0x008] = vectors
    rom[0x008:0x008 + len(boot_ovl)] = boot_ovl
    rom[0x020:0x020 + len(high_rom)] = high_rom
    rom[0x200:0x200 + len(rom_sub)] = rom_sub
    return bytes(rom)


def run_kick(kit, rom_path, mode):
    command = [kit, '--headless', '--no-gpu', '--deterministic',
               '--frames', '1', '--peek', '0x40000', *mode, '--kickstart', str(rom_path)]
    output = subprocess.check_output(command, text=True, stderr=subprocess.STDOUT)
    expected = (
        'peek 00040000 00000011',
        'peek 00040004 00000012',
        'peek 00040008 00000056',
        'peek 0004000C 00000012',
    )
    for line in expected:
        if line not in output:
            raise SystemExit(f'missing {line!r} in {mode or "rec"} Kickstart run\n' + output[-1200:])
    state = re.search(r'run: instructions .*', output)
    if not state:
        raise SystemExit(output[-1200:])
    if not mode:
        counts = re.search(r'code lines dropped (\d+).*\((\d+) native\)', output)
        if not counts or min(map(int, counts.groups())) == 0:
            raise SystemExit('expected native execution and OVL invalidation\n' + output[-1200:])
        print(f'kick {rom_path.stat().st_size // 1024}K:', state.group(), counts.group())
    return state.group()


with tempfile.TemporaryDirectory() as tmp:
    smc = Path(tmp) / 'smc.bin'
    smc.write_bytes(build_smc_image())
    if run_frames(sys.argv[1], smc, ['--interp']) != run_frames(sys.argv[1], smc, []):
        raise SystemExit('Amiga frame hashes or final CPU counters differ')

    for size_kib in (256, 512):
        rom = Path(tmp) / f'kick{size_kib}.rom'
        rom.write_bytes(build_kickstart(size_kib))
        if run_kick(sys.argv[1], rom, ['--interp']) != run_kick(sys.argv[1], rom, []):
            raise SystemExit(f'Kickstart {size_kib}K OVL counters differ')
