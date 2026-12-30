#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Compare the Jaguar interpreter and recompiler across SMC, Cart ROM, Boot ROM overlay, and Blitter DMA."""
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
        raise SystemExit('expected 300 frames with changing background\n' + output[-1200:])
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


def run_case(kit, args, expected_peeks, expect_native=True):
    def once(mode):
        cmd = [kit, '--headless', '--no-gpu', '--deterministic', *mode, *args]
        res = subprocess.run(cmd, text=True, stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
        out = res.stdout
        if res.returncode:
            raise SystemExit(f'command failed ({mode or "rec"}):\n{out[-1200:]}')
        for want in expected_peeks:
            if want not in out:
                raise SystemExit(f'missing {want!r} ({mode or "rec"}):\n{out[-1200:]}')
        state = re.search(r'run: instructions .*', out)
        if not state:
            raise SystemExit(f'missing run summary ({mode or "rec"}):\n{out[-1200:]}')
        if not mode and expect_native:
            counts = re.search(r'code lines dropped (\d+).*\((\d+) native\)', out)
            if not counts or int(counts.group(2)) == 0:
                raise SystemExit(f'expected native execution:\n{out[-1200:]}')
            print('rec-case', state.group(), counts.group())
        return state.group()

    interp_state = once(['--interp'])
    rec_state = once([])
    if interp_state != rec_state:
        raise SystemExit(f'interp vs rec mismatch:\n  interp: {interp_state}\n  rec:    {rec_state}')


# 1. Flat 68000 binary loaded into DRAM at $004000.
# Each VI VBlank ISR increments the immediate of its own MOVEQ instruction in DRAM
# and writes the resulting RGB16 colour to BG ($F00058), so reusing a stale block
# freezes the background colour.
smc_main = bytes.fromhex(
    '23fc 00004030 00000100 '  # move.l #$00004030,$000100.l (vector $40 -> ISR)
    '33fc 0007 00f00028 '      # move.w #$0007,VMODE (VIDEN=1, RGB16)
    '33fc 01f8 00f0004e '      # move.w #$01F8,VI (line 252)
    '33fc 0101 00f000e0 '      # move.w #$0101,INT1 (clear + enable VI)
    '4e72 2000 60fa '          # wait: stop #$2000 / bra.s wait
    '4e71 4e71 4e71 4e71 '     # pad to $004030
)
assert len(smc_main) == 0x30
smc_isr = bytes.fromhex(
    '7001 5280 '               # isr ($4030): moveq #1,d0 / addq.l #1,d0
    '33c0 00f00058 '           # move.w d0,BG
    '5239 00004031 '           # addq.b #1,$004031.l (SMC on MOVEQ immediate)
    '33fc 0101 00f000e0 '      # move.w #$0101,INT1 (ack VI)
    '33fc 0000 00f000e2 '      # move.w #$0000,INT2 (resume)
    '4e73'                     # rte
)

# 2. Cartridge ROM ($800000..$DFFFFF) executing native instructions at $802000.
cart_buf = bytearray(0x4000)
struct.pack_into('>II', cart_buf, 0x0400, 0x04040404, 0x00802000)
cart_code = bytes.fromhex(
    '7029 5280 '               # moveq #$29,d0 / addq.l #1,d0 -> $2A
    '23c0 00010000 '           # move.l d0,$010000.l
    '4e72 2700'                # stop #$2700
)
cart_buf[0x2000:0x2000 + len(cart_code)] = cart_code

# 3. 128 KiB Boot ROM exercising:
#    - Reset through $000000 Boot ROM overlay (ROMHI=0) into $000008
#    - Calling overlay subroutine at $000100 (returns $12)
#    - Writing different DRAM code at $000100 (returns $57) while ROMHI=0
#    - Calling $000100 again while ROMHI=0 (must still return $12)
#    - Jumping to high Boot ROM $E00200, toggling MEMCON1 ROMHI=1 -> DRAM ($57)
#    - Toggling MEMCON1 ROMHI=0 -> Boot ROM overlay again ($12)
#    - Toggling MEMCON1 ROMHI=1 -> DRAM ($57), then patching $000100 via Tom Blitter
#      PATDSEL fill (without toggling MEMCON1) -> must return $37
boot_buf = bytearray(0x20000)
struct.pack_into('>II', boot_buf, 0x0000, 0x001FE000, 0x00000008)
boot_entry = bytes.fromhex(
    '4eb9 00000100 '           # jsr $000100.l (Boot ROM overlay -> $12)
    '23c0 00020000 '           # move.l d0,$020000.l
    '23fc 70555480 00000100 '  # move.l #$70555480,$000100.l (DRAM: moveq #$55,d0 / addq.l #2,d0)
    '33fc 4e75 00000104 '      # move.w #$4E75,$000104.l (DRAM: rts)
    '4eb9 00000100 '           # jsr $000100.l (still ROMHI=0 overlay -> $12)
    '23c0 00020004 '           # move.l d0,$020004.l
    '4ef9 00e00200'            # jmp $00E00200.l (high Boot ROM)
)
boot_sub = bytes.fromhex(
    '7011 5280 4e75'           # $0100: moveq #$11,d0 / addq.l #1,d0 / rts -> $12
)
boot_high = bytes.fromhex(
    '33fc 1861 00f00000 '      # move.w #$1861,MEMCON1 (ROMHI=1 -> DRAM at $000000)
    '4eb9 00000100 '           # jsr $000100.l (DRAM -> $57)
    '23c0 00020008 '           # move.l d0,$020008.l
    '33fc 1860 00f00000 '      # move.w #$1860,MEMCON1 (ROMHI=0 -> Boot ROM overlay)
    '4eb9 00000100 '           # jsr $000100.l (Boot ROM overlay -> $12)
    '23c0 0002000c '           # move.l d0,$02000C.l
    '33fc 1861 00f00000 '      # move.w #$1861,MEMCON1 (ROMHI=1 -> DRAM)
    '4eb9 00000100 '           # jsr $000100.l (cache DRAM block $57 at $000100)
    # Blitter 32bpp PATDSEL fill at $000100: moveq #$33,d0 / addq.l #4,d0 -> $37
    '23fc 00000100 00f02200 '  # A1_BASE = $000100
    '23fc 00000028 00f02204 '  # A1_FLAGS = depth 5 (32bpp)
    '23fc 00000000 00f0220c '  # A1_PIXEL = (0,0)
    '23fc 70335880 00f0226c '  # B_PATD_LO = $70335880
    '23fc 00010001 00f0223c '  # B_COUNT = 1x1
    '23fc 00010000 00f02238 '  # B_CMD = PATDSEL
    '4eb9 00000100 '           # jsr $000100.l (Blitter-patched DRAM -> $37)
    '23c0 00020010 '           # move.l d0,$020010.l
    '4e72 2700'                # stop #$2700
)
boot_buf[0x0008:0x0008 + len(boot_entry)] = boot_entry
boot_buf[0x0100:0x0100 + len(boot_sub)] = boot_sub
boot_buf[0x0200:0x0200 + len(boot_high)] = boot_high

with tempfile.TemporaryDirectory() as tmp:
    kit = sys.argv[1]

    smc_path = Path(tmp) / 'smc.bin'
    smc_path.write_bytes(smc_main + smc_isr)
    if run_frames(kit, smc_path, ['--interp']) != run_frames(kit, smc_path, []):
        raise SystemExit('Jaguar 300-frame hashes or final CPU counters differ')

    cart_path = Path(tmp) / 'cart.j64'
    cart_path.write_bytes(cart_buf)
    run_case(kit, ['--frames', '1', '--peek', '0x10000', str(cart_path)],
             ['peek 00010000 0000002A'])

    boot_path = Path(tmp) / 'boot.rom'
    boot_path.write_bytes(boot_buf)
    run_case(kit, ['--frames', '1', '--peek', '0x20000', '--boot-rom', str(boot_path)],
             ['peek 00020000 00000012',
              'peek 00020004 00000012',
              'peek 00020008 00000057',
              'peek 0002000C 00000012',
              'peek 00020010 00000037'])
