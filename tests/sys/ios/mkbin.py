#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Generate a synthetic ARM64 Mach-O 64-bit executable for ios_kit end-to-end testing.

Includes:
  - MH_MAGIC_64 / CPU_TYPE_ARM64 header
  - LC_SEGMENT_64 (__PAGEZERO, __TEXT, __DATA)
  - LC_MAIN (entryoff = 0x1000)
  - LC_SYMTAB
  - LC_DYLD_CHAINED_FIXUPS (DYLD_CHAINED_PTR_64_OFFSET rebase + bind to _puts/_malloc/_memset/_free)
"""

import os
import struct
import sys


def movz(rd, imm16, shift=0):
    return 0xD2800000 | ((shift // 16) << 21) | ((imm16 & 0xFFFF) << 5) | (rd & 31)


def movk(rd, imm16, shift=0):
    return 0xF2800000 | ((shift // 16) << 21) | ((imm16 & 0xFFFF) << 5) | (rd & 31)


def movn(rd, imm16, shift=0):
    return 0x92800000 | ((shift // 16) << 21) | ((imm16 & 0xFFFF) << 5) | (rd & 31)


def svc(imm16):
    return 0xD4000001 | ((imm16 & 0xFFFF) << 5)


def ldr_u64(rt, rn, off):
    assert off % 8 == 0
    return 0xF9400000 | ((off // 8) << 10) | ((rn & 31) << 5) | (rt & 31)


def ldr_u32(rt, rn, off):
    assert off % 4 == 0
    return 0xB9400000 | ((off // 4) << 10) | ((rn & 31) << 5) | (rt & 31)


def str_u32(rt, rn, off):
    assert off % 4 == 0
    return 0xB9000000 | ((off // 4) << 10) | ((rn & 31) << 5) | (rt & 31)


def cmp_x(rn, rm):
    return 0xEB00001F | ((rm & 31) << 16) | ((rn & 31) << 5)


def b_ne(insns):
    return 0x54000001 | ((insns & 0x7FFFF) << 5)


def mov_x(rd, rm):
    return 0xAA0003E0 | ((rm & 31) << 16) | (rd & 31)


def blr(rn):
    return 0xD63F0000 | ((rn & 31) << 5)


def mrs_tpidrro(rt):
    return 0xD53BD060 | (rt & 31)


def build_code():
    # __TEXT at 0x100000000 (entry at +0x1000)
    # __DATA at 0x100004000 (results at +0x00..0x24, chained fixup table at +0x100..0x128)
    # Strings in __TEXT:
    #   0x100002000: "Chained fixup OK\0"
    #   0x100002020: "Hello iOS!\n" (11 bytes)
    code = [
        # X19 = 0x100004000 (__DATA)
        movz(19, 0x4000, 0),
        movk(19, 0x0001, 32),
        # Read TPIDRRO_EL0 -> X20, load TSD slot 0 -> X21, verify X20 == X21
        mrs_tpidrro(20),
        ldr_u64(21, 20, 0),
        cmp_x(20, 21),
        b_ne(4),
        movz(8, 0x6401, 0),
        movk(8, 0x105A, 16),  # 0x105A6401
        str_u32(8, 19, 0x00),
        # Mach traps: -26 reply_port, -27 thread_self, -28 task_self, -3 abstime
        movn(16, 25),
        svc(0x80),
        str_u32(0, 19, 0x04),
        movn(16, 26),
        svc(0x80),
        str_u32(0, 19, 0x08),
        movn(16, 27),
        svc(0x80),
        str_u32(0, 19, 0x0C),
        movn(16, 2),
        svc(0x80),
        str_u32(0, 19, 0x10),
        # BSD getpid (20)
        movz(16, 20),
        svc(0x80),
        str_u32(0, 19, 0x14),
        # BSD bsdthread_register (366)
        movz(16, 366),
        svc(0x80),
        # BSD write(1, 0x100002020, 11) -> "Hello iOS!\n"
        movz(0, 1),
        movz(1, 0x2020, 0),
        movk(1, 0x0001, 32),
        movz(2, 11),
        movz(16, 4),
        svc(0x80),
        # Call bound _puts(rebased_str) via chained fixups at [X19 + 0x100], [X19 + 0x108]
        ldr_u64(0, 19, 0x100),
        ldr_u64(9, 19, 0x108),
        blr(9),
        # Call bound _malloc(64), _memset(p, 0x5A, 64), read word, _free(p)
        movz(0, 64),
        ldr_u64(9, 19, 0x110),
        blr(9),
        mov_x(23, 0),
        movz(1, 0x5A),
        movz(2, 64),
        ldr_u64(9, 19, 0x118),
        blr(9),
        ldr_u32(24, 23, 0),
        str_u32(24, 19, 0x18),
        mov_x(0, 23),
        ldr_u64(9, 19, 0x120),
        blr(9),
        # Verify x18 preserved == TPIDRRO_EL0 (X20)
        cmp_x(18, 20),
        b_ne(4),
        movz(8, 0x600D, 0),
        movk(8, 0x600D, 16),
        str_u32(8, 19, 0x1C),
        # BSD exit(0)
        movz(0, 0),
        movz(16, 1),
        svc(0x80),
    ]
    return b"".join(struct.pack("<I", insn) for insn in code)


def seg_cmd(name, vmaddr, vmsize, fileoff, filesize, maxprot, initprot):
    return struct.pack(
        "<II16sQQQQIIII",
        0x19,  # LC_SEGMENT_64
        72,
        name.encode("ascii").ljust(16, b"\x00"),
        vmaddr,
        vmsize,
        fileoff,
        filesize,
        maxprot,
        initprot,
        0,
        0,
    )


def build_macho():
    # File layout:
    #   0x0000..0x3FFF: __TEXT (header, load cmds, code at 0x1000, strings at 0x2000)
    #   0x4000..0x7FFF: __DATA (results at +0x00, chained fixups pointers at +0x100)
    #   0x8000..0x8FFF: __LINKEDIT (chained fixups at 0x8000, symtab at 0x8400, strtab at 0x8500)
    buf = bytearray(0x9000)

    lc_pagezero = seg_cmd("__PAGEZERO", 0, 0x100000000, 0, 0, 0, 0)
    lc_text = seg_cmd("__TEXT", 0x100000000, 0x4000, 0, 0x4000, 5, 5)
    lc_data = seg_cmd("__DATA", 0x100004000, 0x4000, 0x4000, 0x4000, 3, 3)
    lc_linkedit = seg_cmd("__LINKEDIT", 0x100008000, 0x1000, 0x8000, 0x1000, 1, 1)
    lc_main = struct.pack("<IIQQ", 0x80000028, 24, 0x1000, 0)
    lc_symtab = struct.pack("<IIIIII", 0x02, 24, 0x8400, 1, 0x8500, 16)
    lc_fixups = struct.pack("<IIII", 0x80000034, 16, 0x8000, 0x200)

    cmds = lc_pagezero + lc_text + lc_data + lc_linkedit + lc_main + lc_symtab + lc_fixups
    hdr = struct.pack(
        "<IIIIIIII",
        0xFEEDFACF,  # MH_MAGIC_64
        0x0100000C,  # CPU_TYPE_ARM64
        0,           # CPU_SUBTYPE_ARM64_ALL
        2,           # MH_EXECUTE
        7,           # ncmds
        len(cmds),   # sizeofcmds
        0x00200085,  # MH_NOUNDEFS | MH_DYLDLINK | MH_TWOLEVEL | MH_PIE
        0,
    )
    buf[0 : len(hdr)] = hdr
    buf[len(hdr) : len(hdr) + len(cmds)] = cmds

    # Code at __TEXT + 0x1000
    code = build_code()
    buf[0x1000 : 0x1000 + len(code)] = code

    # Strings at __TEXT + 0x2000
    s1 = b"Chained fixup OK\x00"
    s2 = b"Hello iOS!\n"
    buf[0x2000 : 0x2000 + len(s1)] = s1
    buf[0x2020 : 0x2020 + len(s2)] = s2

    # __DATA chained fixup slots at 0x4100 (DYLD_CHAINED_PTR_64_OFFSET, stride=4 -> next=2 is +8 bytes)
    # +0x100: rebase to __TEXT + 0x2000 (bind=0, next=2)
    # +0x108: bind ordinal 0 (_puts, bind=1, next=2)
    # +0x110: bind ordinal 1 (_malloc, bind=1, next=2)
    # +0x118: bind ordinal 2 (_memset, bind=1, next=2)
    # +0x120: bind ordinal 3 (_free, bind=1, next=0)
    slots = [
        (2 << 51) | 0x2000,
        (1 << 63) | (2 << 51) | 0,
        (1 << 63) | (2 << 51) | 1,
        (1 << 63) | (2 << 51) | 2,
        (1 << 63) | (0 << 51) | 3,
    ]
    for idx, val in enumerate(slots):
        struct.pack_into("<Q", buf, 0x4100 + idx * 8, val)

    # LC_DYLD_CHAINED_FIXUPS blob at 0x8000
    fix = 0x8000
    starts_off = 32
    imports_off = 128
    symbols_off = 160
    struct.pack_into("<IIIIIII", buf, fix, 0, starts_off, imports_off, symbols_off, 4, 1, 0)
    # dyld_chained_starts_in_image (4 segments: PAGEZERO, TEXT, DATA, LINKEDIT)
    img = fix + starts_off
    seg_info_rel = 20  # 4 + 4*4
    struct.pack_into("<IIIII", buf, img, 4, 0, 0, seg_info_rel, 0)
    # dyld_chained_starts_in_segment for __DATA
    seg = img + seg_info_rel
    struct.pack_into("<IHHQIHH", buf, seg, 24, 0x4000, 6, 0x4000, 0, 1, 0x0100)
    # imports (DYLD_CHAINED_IMPORT: name_offset in bits [31:9])
    sym_names = [b"_puts\x00", b"_malloc\x00", b"_memset\x00", b"_free\x00"]
    sym_cursor = 0
    for idx, name in enumerate(sym_names):
        struct.pack_into("<I", buf, fix + imports_off + idx * 4, (sym_cursor << 9) | 1)
        buf[fix + symbols_off + sym_cursor : fix + symbols_off + sym_cursor + len(name)] = name
        sym_cursor += len(name)

    # Minimal LC_SYMTAB entry (_main at 0x100001000)
    struct.pack_into("<IBBHQ", buf, 0x8400, 1, 0x0F, 1, 0, 0x100001000)
    buf[0x8500 : 0x8507] = b"\x00_main\x00"

    return bytes(buf)


def main():
    if len(sys.argv) != 2:
        sys.exit("usage: mkbin.py OUT.macho")
    out = sys.argv[1]
    os.makedirs(os.path.dirname(os.path.abspath(out)), exist_ok=True)
    with open(out, "wb") as f:
        f.write(build_macho())


if __name__ == "__main__":
    main()
