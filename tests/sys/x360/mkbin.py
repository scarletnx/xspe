#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Generate a synthetic uncompressed Xbox 360 XEX2 (with xboxkrnl.exe/xam.xex ordinal imports)
and a big-endian PPC64 ELF64 binary for x360_kit_xex and x360_kit_elf tests."""

import os
import struct
import sys


def lis(rt, imm16):
    return (15 << 26) | (rt << 21) | (0 << 16) | (imm16 & 0xFFFF)

def li(rt, imm16):
    return (14 << 26) | (rt << 21) | (0 << 16) | (imm16 & 0xFFFF)

def ori(ra, rs, imm16):
    return (24 << 26) | (rs << 21) | (ra << 16) | (imm16 & 0xFFFF)

def addi(rt, ra, imm16):
    return (14 << 26) | (rt << 21) | (ra << 16) | (imm16 & 0xFFFF)

def lwz(rt, d, ra):
    return (32 << 26) | (rt << 21) | (ra << 16) | (d & 0xFFFF)

def lhz(rt, d, ra):
    return (40 << 26) | (rt << 21) | (ra << 16) | (d & 0xFFFF)

def stw(rs, d, ra):
    return (36 << 26) | (rs << 21) | (ra << 16) | (d & 0xFFFF)

def std(rs, ds, ra):
    return (62 << 26) | (rs << 21) | (ra << 16) | (ds & 0xFFFC)

def stdu(rs, ds, ra):
    return (62 << 26) | (rs << 21) | (ra << 16) | (ds & 0xFFFC) | 1

def ld(rt, ds, ra):
    return (58 << 26) | (rt << 21) | (ra << 16) | (ds & 0xFFFC)

def mr(ra, rs):
    return (31 << 26) | (rs << 21) | (ra << 16) | (rs << 11) | (444 << 1)

def mflr(rt):
    return (31 << 26) | (rt << 21) | (8 << 16) | (339 << 1)

def mtlr(rs):
    return (31 << 26) | (rs << 21) | (8 << 16) | (467 << 1)

def mtctr(rs):
    return (31 << 26) | (rs << 21) | (9 << 16) | (467 << 1)

def bctrl():
    return (19 << 26) | (20 << 21) | (528 << 1) | 1

def blr():
    return 0x4E800020

def sc():
    return 0x44000002


def build_xex2(path):
    """Build an uncompressed XEX2 with xboxkrnl.exe ordinal imports (data + function) at 0x82000000."""
    image_base = 0x82000000
    iat_off = 0x0400  # 0x82000400: 10 IAT/data slots

    # IAT slot offsets from r28 (= 0x82000400):
    #   +0x00: xboxkrnl ord 114 (KeQueryPerformanceFrequency)
    #   +0x04: xboxkrnl ord 177 (MmAllocatePhysicalMemory)
    #   +0x08: xboxkrnl ord 204 (NtAllocateVirtualMemory)
    #   +0x0C: xboxkrnl ord 342 (XboxKrnlVersion - DATA export!)
    #   +0x10: xboxkrnl ord 154 (KeTlsAlloc)
    #   +0x14: xboxkrnl ord 157 (KeTlsSetValue)
    #   +0x18: xboxkrnl ord 156 (KeTlsGetValue)
    #   +0x1C: xboxkrnl ord 456 (VdSetDisplayMode)
    #   +0x20: xboxkrnl ord 461 (VdSwap)
    #   +0x24: xboxkrnl ord 13  (ExTerminateThread)
    def call_iat(slot_off):
        return [lwz(12, slot_off, 28), mtctr(12), bctrl()]

    code = [
        mflr(0),
        stdu(1, -64, 1),
        std(0, 72, 1),
        # r31 = 00200000h results buffer, r28 = 82000400h IAT base
        lis(31, 0x0020),
        lis(28, 0x8200),
        ori(28, 28, iat_off),
        # [0] KeQueryPerformanceFrequency() -> 02F909B8h
        *call_iat(0x00),
        stw(3, 0, 31),
        # [4] r30 = MmAllocatePhysicalMemory(0, 12288) -> 01000000h
        li(3, 0), li(4, 12288),
        *call_iat(0x04),
        mr(30, 3),
        stw(30, 4, 31),
        # [8] NtAllocateVirtualMemory(&[32], &[36]) -> 40000000h
        lis(5, 0x0001), stw(5, 36, 31),
        addi(3, 31, 32), addi(4, 31, 36),
        *call_iat(0x08),
        lwz(3, 32, 31),
        stw(3, 8, 31),
        # [12] XboxKrnlVersion data export: major (u16) << 16 | build (u16) -> 00024497h
        lwz(4, 0x0C, 28),
        lhz(5, 0, 4),        # major = 2
        lhz(6, 4, 4),        # build = 17559 = 0x4497
        lis(7, 0),
        # combine: (major << 16) | build via (5 << 16) -> use rlwimi or lis/ori via memory
        # Store major at [40] (u16) and build at [42] (u16), load u32 -> 0x00024497!
        (44 << 26) | (5 << 21) | (31 << 16) | 40,  # sth r5, 40(r31)
        (44 << 26) | (6 << 21) | (31 << 16) | 42,  # sth r6, 42(r31)
        lwz(3, 40, 31),
        stw(3, 12, 31),
        # [16] TLS alloc -> set 0xA5A5 -> get -> 0000A5A5h
        *call_iat(0x10),
        mr(29, 3),
        mr(3, 29), li(4, 0), ori(4, 4, 0xA5A5),
        *call_iat(0x14),
        mr(3, 29),
        *call_iat(0x18),
        stw(3, 16, 31),
        # VdSetDisplayMode(64, 48, 64, 0)
        li(3, 64), li(4, 48), li(5, 64), li(6, 0),
        *call_iat(0x1C),
        # Paint 4 corner pixels in FB (r30)
        lis(5, 0x00FF), stw(5, 0, 30),
        li(5, 0), ori(5, 5, 0xFF00), stw(5, 252, 30),
        li(5, 0x00FF), stw(5, 12032, 30),
        lis(5, 0x00FF), ori(5, 5, 0xFFFF), stw(5, 12284, 30),
        # VdSwap(r30)
        mr(3, 30),
        *call_iat(0x20),
        # [20] Sentinel 600D3600h
        lis(5, 0x600D), ori(5, 5, 0x3600),
        stw(5, 20, 31),
        # ExTerminateThread(0)
        li(3, 0),
        *call_iat(0x24),
        ld(0, 72, 1), addi(1, 1, 64), mtlr(0), blr(),
    ]

    code_bytes = b"".join(struct.pack(">I", w) for w in code)
    assert len(code_bytes) <= iat_off

    # Build basefile: code at 0x0000, IAT descriptors at 0x0400
    # XEX2 import descriptor word: (type << 24) | (lib_idx << 16) | ordinal
    iat_words = [
        (1 << 24) | 114,  # func: KeQueryPerformanceFrequency
        (1 << 24) | 177,  # func: MmAllocatePhysicalMemory
        (1 << 24) | 204,  # func: NtAllocateVirtualMemory
        (0 << 24) | 342,  # data: XboxKrnlVersion
        (1 << 24) | 154,  # func: KeTlsAlloc
        (1 << 24) | 157,  # func: KeTlsSetValue
        (1 << 24) | 156,  # func: KeTlsGetValue
        (1 << 24) | 456,  # func: VdSetDisplayMode
        (1 << 24) | 461,  # func: VdSwap
        (1 << 24) | 13,   # func: ExTerminateThread
    ]
    basefile = code_bytes.ljust(iat_off, b"\x00") + b"".join(struct.pack(">I", w) for w in iat_words)

    # XEX2 optional headers:
    # 1. File format info (#x000003FF): enc=0, comp=0
    # 2. Entry point (#x00010100): 0x82000000
    # 3. Image base (#x00010201): 0x82000000
    # 4. Import libraries (#x000103FF)
    hdr_cnt = 4
    dir_end = 24 + hdr_cnt * 8  # 56
    fmt_off = dir_end
    fmt_blob = struct.pack(">IHH", 8, 0, 0)  # size=8, enc=0, comp=0

    imp_off = fmt_off + len(fmt_blob)
    str_tbl = b"xboxkrnl.exe\x00\x00\x00\x00"  # 16 bytes, 4-byte aligned
    rec_vas = [image_base + iat_off + i * 4 for i in range(len(iat_words))]
    lib_hdr_size = 0x28 + len(rec_vas) * 4
    lib_blk = (
        struct.pack(">I", lib_hdr_size)
        + b"\x00" * 20  # SHA-1 digest placeholder
        + struct.pack(">IIIHH", 1, 0x20000000, 0x20000000, 0, len(rec_vas))
        + b"".join(struct.pack(">I", va) for va in rec_vas)
    )
    imp_total = 12 + len(str_tbl) + len(lib_blk)
    imp_blob = struct.pack(">III", imp_total, len(str_tbl), 1) + str_tbl + lib_blk

    pe_off = (imp_off + len(imp_blob) + 15) & ~15
    pad_len = pe_off - (imp_off + len(imp_blob))

    xex_hdr = struct.pack(">IIIIII", 0x58455832, 0x00000001, pe_off, 0, 0, hdr_cnt)
    opt_dir = (
        struct.pack(">II", 0x000003FF, fmt_off)
        + struct.pack(">II", 0x00010100, image_base)
        + struct.pack(">II", 0x00010201, image_base)
        + struct.pack(">II", 0x000103FF, imp_off)
    )

    data = xex_hdr + opt_dir + fmt_blob + imp_blob + (b"\x00" * pad_len) + basefile
    with open(path, "wb") as f:
        f.write(data)


def build_elf64(path):
    """Build a big-endian PPC64 ELF64 using direct sc syscalls."""
    entry = 0x82000000
    code = [
        mflr(0),
        stdu(1, -64, 1),
        std(0, 72, 1),
        lis(31, 0x0020),
        # [0] KeQueryPerformanceFrequency (114)
        li(11, 114), sc(),
        stw(3, 0, 31),
        # [4] MmAllocatePhysicalMemory(0, 12288) (177)
        li(3, 0), li(4, 12288), li(11, 177), sc(),
        mr(30, 3),
        stw(30, 4, 31),
        # [8] NtAllocateVirtualMemory (204)
        lis(5, 0x0001), stw(5, 36, 31),
        addi(3, 31, 32), addi(4, 31, 36), li(11, 204), sc(),
        lwz(3, 32, 31),
        stw(3, 8, 31),
        # [12] KeGetCurrentProcessType (102) -> 1
        li(11, 102), sc(),
        stw(3, 12, 31),
        # [16] TLS alloc/set/get -> 0000A5A5h
        li(11, 154), sc(),
        mr(29, 3),
        mr(3, 29), li(4, 0), ori(4, 4, 0xA5A5), li(11, 157), sc(),
        mr(3, 29), li(11, 156), sc(),
        stw(3, 16, 31),
        # VdSetDisplayMode(64, 48, 64, 0) + corners + VdSwap
        li(3, 64), li(4, 48), li(5, 64), li(6, 0), li(11, 456), sc(),
        lis(5, 0x00FF), stw(5, 0, 30),
        li(5, 0), ori(5, 5, 0xFF00), stw(5, 252, 30),
        li(5, 0x00FF), stw(5, 12032, 30),
        lis(5, 0x00FF), ori(5, 5, 0xFFFF), stw(5, 12284, 30),
        mr(3, 30), li(11, 461), sc(),
        # [20] Sentinel 600D3600h
        lis(5, 0x600D), ori(5, 5, 0x3600),
        stw(5, 20, 31),
        # Return 0 -> LR ExTerminateThread thunk
        li(3, 0),
        ld(0, 72, 1), addi(1, 1, 64), mtlr(0), blr(),
    ]
    code_bytes = b"".join(struct.pack(">I", w) for w in code)
    ehdr_sz = 64
    phdr_sz = 56
    seg_off = ehdr_sz + phdr_sz
    ehdr = struct.pack(
        ">16sHHIQQQIHHHHHH",
        b"\x7fELF\x02\x02\x01\x00" + b"\x00" * 8,
        2,       # ET_EXEC
        21,      # EM_PPC64
        1,       # EV_CURRENT
        entry,
        ehdr_sz,
        0,
        0,
        ehdr_sz,
        phdr_sz,
        1,
        0,
        0,
        0,
    )
    phdr = struct.pack(
        ">IIQQQQQQ",
        1,               # PT_LOAD
        5,               # PF_R | PF_X
        seg_off,
        entry,
        entry,
        len(code_bytes),
        len(code_bytes),
        0x1000,
    )
    with open(path, "wb") as f:
        f.write(ehdr + phdr + code_bytes)


def main():
    if len(sys.argv) != 3:
        sys.exit("usage: mkbin.py <out.xex> <out.elf>")
    for p in sys.argv[1:]:
        d = os.path.dirname(p)
        if d:
            os.makedirs(d, exist_ok=True)
    build_xex2(sys.argv[1])
    build_elf64(sys.argv[2])


if __name__ == "__main__":
    main()
