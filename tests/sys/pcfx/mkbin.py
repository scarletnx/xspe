#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Generate a synthetic NEC PC-FX V810 ELF32 image for pcfx_kit end-to-end testing."""
import os
import struct
import sys


def enc16(op, r2, r1):
    return ((op & 0x3F) << 10) | ((r2 & 31) << 5) | (r1 & 31)


def enc32(op, r2, r1, imm):
    return [enc16(op, r2, r1), imm & 0xFFFF]


def bcond(cond, disp):
    return (0x8000 | ((cond & 0xF) << 9) | (disp & 0x1FF))


def jr(disp):
    d = disp & 0x3FFFFFF
    return [(0x2A << 10) | (d >> 16), d & 0xFFFF]


def assemble(prog, origin):
    labels = {}
    pc = origin
    for insn in prog:
        if isinstance(insn, str):
            labels[insn] = pc
        else:
            op = insn[0]
            pc += 2 if op in ('movi', 'add5', 'ei', 'halt', 'reti', 'bne', 'br') else 4
    out = []
    pc = origin
    for insn in prog:
        if isinstance(insn, str):
            continue
        op = insn[0]
        if op == 'movi':
            out.append(enc16(0x10, insn[2], insn[1] & 31))
            pc += 2
        elif op == 'add5':
            out.append(enc16(0x11, insn[2], insn[1] & 31))
            pc += 2
        elif op == 'ei':
            out.append(enc16(0x16, 0, 0))
            pc += 2
        elif op == 'reti':
            out.append(enc16(0x19, 0, 0))
            pc += 2
        elif op == 'halt':
            out.append(enc16(0x1A, 0, 0))
            pc += 2
        elif op == 'br':
            target = labels[insn[1]] if isinstance(insn[1], str) else pc + insn[1]
            out.append(bcond(5, target - pc))
            pc += 2
        elif op == 'bne':
            target = labels[insn[1]] if isinstance(insn[1], str) else pc + insn[1]
            out.append(bcond(10, target - pc))
            pc += 2
        elif op == 'movea':
            out.extend(enc32(0x28, insn[3], insn[2], insn[1]))
            pc += 4
        elif op == 'jr':
            target = labels[insn[1]] if isinstance(insn[1], str) else pc + insn[1]
            out.extend(jr(target - pc))
            pc += 4
        elif op == 'ori':
            out.extend(enc32(0x2C, insn[3], insn[2], insn[1]))
            pc += 4
        elif op == 'movhi':
            out.extend(enc32(0x2F, insn[3], insn[2], insn[1]))
            pc += 4
        elif op == 'ldw':
            out.extend(enc32(0x33, insn[3], insn[2], insn[1]))
            pc += 4
        elif op == 'stw':
            out.extend(enc32(0x37, insn[1], insn[3], insn[2]))
            pc += 4
        elif op == 'inh':
            out.extend(enc32(0x39, insn[3], insn[2], insn[1]))
            pc += 4
        elif op == 'outh':
            out.extend(enc32(0x3D, insn[1], insn[3], insn[2]))
            pc += 4
        else:
            raise ValueError(f'unknown op {op}')
    return b''.join(struct.pack('<H', h) for h in out)


MAIN_ORG = 0x00000200
ISR_TMR = 0xFFFFFC00
ISR_VDCA = 0xFFFFFC80
VEC_LVL9 = 0xFFFFFE90
VEC_LVL14 = 0xFFFFFEE0

MAIN_PROG = [
    ('movea', 0x0300, 0, 10),
    ('movea', 0x0400, 0, 11),
    ('movea', 0x0500, 0, 12),
    # HuC6261 VCE palette
    ('movi', 1, 1), ('outh', 1, 0, 10), ('outh', 0, 4, 10),
    ('movi', 2, 1), ('outh', 1, 0, 10),
    ('ori', 0x20F7, 0, 2), ('outh', 2, 4, 10),
    ('ori', 0x505F, 0, 2), ('outh', 2, 4, 10),
    ('ori', 0x9632, 0, 2), ('outh', 2, 4, 10),
    ('movi', 1, 1), ('outh', 1, 0, 10), ('ori', 0x0101, 0, 2), ('outh', 2, 4, 10),
    ('movi', 2, 1), ('outh', 1, 0, 10), ('ori', 0xD02B, 0, 2), ('outh', 2, 4, 10),
    ('movi', 4, 1), ('outh', 1, 0, 10), ('outh', 0, 4, 10),
    ('movi', 8, 1), ('outh', 1, 0, 10), ('ori', 0x0899, 0, 2), ('outh', 2, 4, 10),
    ('outh', 0, 0, 10), ('ori', 0x3000, 0, 2), ('outh', 2, 4, 10),
    # VDC-A
    ('movi', 9, 1), ('outh', 1, 0, 11), ('outh', 0, 4, 11),
    ('movi', 7, 1), ('outh', 1, 0, 11), ('outh', 0, 4, 11),
    ('movi', 8, 1), ('outh', 1, 0, 11), ('outh', 0, 4, 11),
    ('outh', 0, 0, 11), ('outh', 0, 4, 11),
    ('movi', 2, 1), ('outh', 1, 0, 11),
    ('movi', 1, 2), ('outh', 2, 4, 11), ('outh', 2, 4, 11),
    ('outh', 0, 0, 11), ('ori', 0x0010, 0, 2), ('outh', 2, 4, 11),
    ('movi', 2, 1), ('outh', 1, 0, 11),
    ('movi', 8, 3), ('ori', 0x00FF, 0, 2),
    'loop_va_t0', ('outh', 2, 4, 11), ('add5', -1, 3), ('bne', 'loop_va_t0'),
    ('movi', 8, 3),
    'loop_va_t1', ('outh', 0, 4, 11), ('add5', -1, 3), ('bne', 'loop_va_t1'),
    ('outh', 0, 0, 11), ('ori', 0x0040, 0, 2), ('outh', 2, 4, 11),
    ('movi', 2, 1), ('outh', 1, 0, 11),
    ('ori', 16, 0, 3), ('ori', 0xFFFF, 0, 2),
    'loop_va_s0', ('outh', 2, 4, 11), ('add5', -1, 3), ('bne', 'loop_va_s0'),
    ('ori', 48, 0, 3),
    'loop_va_s1', ('outh', 0, 4, 11), ('add5', -1, 3), ('bne', 'loop_va_s1'),
    ('outh', 0, 0, 11), ('ori', 0x0400, 0, 2), ('outh', 2, 4, 11),
    ('movi', 2, 1), ('outh', 1, 0, 11),
    ('ori', 0x0070, 0, 2), ('outh', 2, 4, 11),
    ('ori', 0x0060, 0, 2), ('outh', 2, 4, 11),
    ('movi', 2, 2), ('outh', 2, 4, 11),
    ('ori', 0x0080, 0, 2), ('outh', 2, 4, 11),
    ('ori', 0x0013, 0, 1), ('outh', 1, 0, 11), ('ori', 0x0400, 0, 2), ('outh', 2, 4, 11),
    ('movi', 5, 1), ('outh', 1, 0, 11), ('ori', 0x00C8, 0, 2), ('outh', 2, 4, 11),
    # VDC-B
    ('movi', 9, 1), ('outh', 1, 0, 12), ('outh', 0, 4, 12),
    ('movi', 7, 1), ('outh', 1, 0, 12), ('outh', 0, 4, 12),
    ('movi', 8, 1), ('outh', 1, 0, 12), ('outh', 0, 4, 12),
    ('outh', 0, 0, 12), ('movi', 1, 2), ('outh', 2, 4, 12),
    ('movi', 2, 1), ('outh', 1, 0, 12),
    ('movi', 1, 2), ('outh', 2, 4, 12), ('outh', 2, 4, 12),
    ('outh', 0, 0, 12), ('ori', 0x0010, 0, 2), ('outh', 2, 4, 12),
    ('movi', 2, 1), ('outh', 1, 0, 12),
    ('movi', 8, 3), ('ori', 0xFF00, 0, 2),
    'loop_vb_t0', ('outh', 2, 4, 12), ('add5', -1, 3), ('bne', 'loop_vb_t0'),
    ('movi', 8, 3),
    'loop_vb_t1', ('outh', 0, 4, 12), ('add5', -1, 3), ('bne', 'loop_vb_t1'),
    ('movi', 5, 1), ('outh', 1, 0, 12), ('ori', 0x0080, 0, 2), ('outh', 2, 4, 12),
    # Timer & ICU
    ('movea', 0x0F00, 0, 13),
    ('ori', 0x4000, 0, 2), ('outh', 2, 0x80, 13),
    ('movi', 3, 2), ('outh', 2, 0, 13),
    ('movea', 0x0E00, 0, 14),
    ('movi', 8, 2), ('outh', 2, 0x40, 14),
    ('ori', 0x0030, 0, 2), ('outh', 2, 0x80, 14),
    ('ori', 0x005D, 0, 2), ('outh', 2, 0, 14),
    # Sentinel & idle loop
    ('movea', 0x1000, 0, 15),
    ('movhi', 0x5043, 0, 2), ('ori', 0x4658, 2, 2),
    ('stw', 2, 0, 15),
    ('stw', 0, 4, 15),
    ('stw', 0, 8, 15),
    ('ei',),
    'wait_loop', ('halt',), ('br', 'wait_loop'),
]

ISR_TMR_PROG = [
    ('movea', 0x0F00, 0, 20),
    ('movi', 3, 21), ('outh', 21, 0, 20),
    ('movea', 0x1000, 0, 20),
    ('ldw', 8, 20, 21), ('add5', 1, 21), ('stw', 21, 8, 20),
    ('reti',),
]

ISR_VDCA_PROG = [
    ('movea', 0x0400, 0, 20),
    ('inh', 0, 20, 21),
    ('movea', 0x1000, 0, 20),
    ('ldw', 4, 20, 21), ('add5', 1, 21), ('stw', 21, 4, 20),
    ('reti',),
]


def build_elf(out_path):
    code = assemble(MAIN_PROG, MAIN_ORG)
    rom = bytearray(0x400)
    tmr = assemble(ISR_TMR_PROG, ISR_TMR)
    vdca = assemble(ISR_VDCA_PROG, ISR_VDCA)
    vec9 = assemble([('jr', ISR_TMR - VEC_LVL9)], VEC_LVL9)
    vec14 = assemble([('jr', ISR_VDCA - VEC_LVL14)], VEC_LVL14)
    rom[0x000:len(tmr)] = tmr
    rom[0x080:0x080 + len(vdca)] = vdca
    rom[0x290:0x290 + len(vec9)] = vec9
    rom[0x2E0:0x2E0 + len(vec14)] = vec14

    ehdr_sz = 52
    phdr_sz = 32
    phnum = 2
    code_off = ehdr_sz + phdr_sz * phnum
    rom_off = code_off + len(code)

    ehdr = struct.pack(
        '<16sHHIIIIIHHHHHH',
        b'\x7fELF\x01\x01\x01' + b'\x00' * 9,
        2, 36, 1, MAIN_ORG, ehdr_sz, 0, 0, ehdr_sz, phdr_sz, phnum, 0, 0, 0,
    )
    ph0 = struct.pack('<IIIIIIII', 1, code_off, MAIN_ORG, MAIN_ORG, len(code), len(code), 5, 4)
    ph1 = struct.pack('<IIIIIIII', 1, rom_off, ISR_TMR, ISR_TMR, len(rom), len(rom), 5, 4)

    os.makedirs(os.path.dirname(os.path.abspath(out_path)), exist_ok=True)
    with open(out_path, 'wb') as f:
        f.write(ehdr + ph0 + ph1 + code + bytes(rom))


if __name__ == '__main__':
    build_elf(sys.argv[1])
