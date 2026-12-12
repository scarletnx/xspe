#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Generate a zlib-compressed Cafe OS .rpx and a standard big-endian PowerPC ELF32 for Wii U tests."""

import os
import struct
import sys
import zlib


def mfspr(rd, spr):
    return (31 << 26) | (rd << 21) | ((spr & 31) << 16) | ((spr >> 5) << 11) | (339 << 1)


def lis(rd, imm):
    return (15 << 26) | (rd << 21) | (imm & 0xFFFF)


def ori(ra, rs, imm):
    return (24 << 26) | (rs << 21) | (ra << 16) | (imm & 0xFFFF)


def li(rd, simm):
    return (14 << 26) | (rd << 21) | (simm & 0xFFFF)


def addi(rd, ra, simm):
    return (14 << 26) | (rd << 21) | (ra << 16) | (simm & 0xFFFF)


def mr(ra, rs):
    return (31 << 26) | (rs << 21) | (ra << 16) | (rs << 11) | (444 << 1)


def stw(rs, d, ra):
    return (36 << 26) | (rs << 21) | (ra << 16) | (d & 0xFFFF)


def stwu(rs, d, ra):
    return (37 << 26) | (rs << 21) | (ra << 16) | (d & 0xFFFF)


def lwz(rd, d, ra):
    return (32 << 26) | (rd << 21) | (ra << 16) | (d & 0xFFFF)


def mflr(rd):
    return mfspr(rd, 8)


def mtlr(rs):
    return (31 << 26) | (rs << 21) | (8 << 16) | (467 << 1)


def bl_placeholder():
    return 0x48000001  # patched by R_PPC_REL24


def blr():
    return 0x4E800020


def sc():
    return 0x44000002


def build_program(use_relocs):
    """Build PowerPC code stream; returns (code_bytes, [(word_idx, import_name), ...])."""
    insns = []
    relocs = []

    def emit(w):
        insns.append(w)

    def call(name, cafe_id):
        if use_relocs:
            relocs.append((len(insns), name))
            emit(bl_placeholder())
        else:
            emit(li(0, cafe_id))
            emit(sc())

    emit(mflr(0))
    emit(stwu(1, -32, 1))
    emit(stw(0, 36, 1))
    emit(lis(31, 0x1020))
    # [0] PVR (70010201h)
    emit(mfspr(3, 287))
    emit(stw(3, 0, 31))
    # [4] LT_CHIPREVID (CAFE0021h)
    emit(lis(4, 0x0D80))
    emit(lwz(3, 0x05A0, 4))
    emit(stw(3, 4, 31))
    # [8] OSGetCoreId() -> 1
    call("OSGetCoreId", 1)
    emit(stw(3, 8, 31))
    # [12] OSGetCoreCount() -> 3
    call("OSGetCoreCount", 2)
    emit(stw(3, 12, 31))
    # [16] OSAllocFromSystem(64*48*4, 64) -> r30 (12000000h)
    emit(li(3, 64 * 48 * 4))
    emit(li(4, 64))
    call("OSAllocFromSystem", 6)
    emit(mr(30, 3))
    emit(stw(30, 16, 31))
    # Configure Latte 64x48 display
    emit(lis(5, 0x0C20))
    emit(li(6, 64))
    emit(stw(6, 0x6120, 5))
    emit(stw(6, 0x6134, 5))
    emit(li(6, 48))
    emit(stw(6, 0x6138, 5))
    # OSScreenSetBufferEx(0, r30), OSScreenEnableEx(0, 1), Clear, 4 corner pixels, Flip
    emit(li(3, 0))
    emit(mr(4, 30))
    call("OSScreenSetBufferEx", 9)
    emit(li(3, 0))
    emit(li(4, 1))
    call("OSScreenEnableEx", 10)
    emit(li(3, 0))
    emit(lis(4, 0x1122))
    emit(ori(4, 4, 0x33FF))
    call("OSScreenClearBufferEx", 11)
    for x, y, hi, lo in (
        (0, 0, 0xFF00, 0x00FF),
        (63, 0, 0x00FF, 0x00FF),
        (0, 47, 0x0000, 0xFFFF),
        (63, 47, 0xFFFF, 0xFFFF),
    ):
        emit(li(3, 0))
        emit(li(4, x))
        emit(li(5, y))
        emit(lis(6, hi))
        emit(ori(6, 6, lo))
        call("OSScreenPutPixelEx", 12)
    emit(li(3, 0))
    call("OSScreenFlipBuffersEx", 13)
    # [20] sentinel 600D600Dh
    emit(lis(5, 0x600D))
    emit(ori(5, 5, 0x600D))
    emit(stw(5, 20, 31))
    # return 0
    emit(li(3, 0))
    emit(lwz(0, 36, 1))
    emit(addi(1, 1, 32))
    emit(mtlr(0))
    emit(blr())

    return b"".join(struct.pack(">I", w) for w in insns), relocs


def write_rpx(path):
    text_raw, relocs = build_program(use_relocs=True)
    text_z = struct.pack(">I", len(text_raw)) + zlib.compress(text_raw)

    # Unique imported names
    names = []
    for _, nm in relocs:
        if nm not in names:
            names.append(nm)

    # Section 3: SHT_RPL_IMPORTS (.fimport_coreinit)
    imp_data = struct.pack(">II", len(names), 0) + b"coreinit.rpl\x00"
    # Section 4: SHT_STRTAB
    strtab = bytearray(b"\x00")
    name_offs = {}
    for nm in names:
        name_offs[nm] = len(strtab)
        strtab.extend(nm.encode("ascii") + b"\x00")
    # Section 5: SHT_SYMTAB (index 0 null + 1 per import, shndx=2 -> imports section)
    symtab = bytearray(b"\x00" * 16)
    sym_idx = {}
    for idx, nm in enumerate(names, start=1):
        sym_idx[nm] = idx
        symtab.extend(struct.pack(">IIIBBH", name_offs[nm], 0, 0, 0x12, 0, 2))
    # Section 6: SHT_RELA for section 1 (.text), R_PPC_REL24 (10)
    rela = bytearray()
    for word_i, nm in relocs:
        r_off = 0x02000000 + word_i * 4
        r_info = (sym_idx[nm] << 8) | 10
        rela.extend(struct.pack(">III", r_off, r_info, 0))

    # Layout: ELF32 header (52) + 6 section headers (240) + payloads
    ehdr_sz = 52
    shnum = 6
    shoff = ehdr_sz
    cur = shoff + shnum * 40
    payloads = [b"", text_z, imp_data, bytes(strtab), bytes(symtab), bytes(rela)]
    offsets = []
    for p in payloads:
        offsets.append(cur)
        cur += len(p)

    # ELF32 header: e_type=0xFE01 (ET_CAFE_RPL), e_machine=20 (EM_PPC), entry=0x02000000
    ehdr = struct.pack(
        ">4sBBBBB7sHHIIIIIHHHHHH",
        b"\x7fELF", 1, 2, 1, 0xCA, 0xFE, b"\x00" * 7,
        0xFE01, 20, 1, 0x02000000, 0, shoff, 0, 52, 0, 0, 40, shnum, 0,
    )
    shdrs = [
        # 0: SHT_NULL
        struct.pack(">IIIIIIIIII", 0, 0, 0, 0, 0, 0, 0, 0, 0, 0),
        # 1: .text (PROGBITS, ALLOC|EXEC|RPL_ZLIB)
        struct.pack(">IIIIIIIIII", 0, 1, 0x08000006, 0x02000000, offsets[1], len(text_z), 0, 0, 4, 0),
        # 2: .fimport_coreinit (SHT_RPL_IMPORTS)
        struct.pack(">IIIIIIIIII", 0, 0x80000002, 0, 0, offsets[2], len(imp_data), 0, 0, 4, 0),
        # 3: .strtab (SHT_STRTAB)
        struct.pack(">IIIIIIIIII", 0, 3, 0, 0, offsets[3], len(strtab), 0, 0, 1, 0),
        # 4: .symtab (SHT_SYMTAB, sh_link=3)
        struct.pack(">IIIIIIIIII", 0, 2, 0, 0, offsets[4], len(symtab), 3, 1, 4, 16),
        # 5: .rela.text (SHT_RELA, sh_link=4, sh_info=1)
        struct.pack(">IIIIIIIIII", 0, 4, 0, 0, offsets[5], len(rela), 4, 1, 4, 12),
    ]
    with open(path, "wb") as f:
        f.write(ehdr)
        for s in shdrs:
            f.write(s)
        for p in payloads[1:]:
            f.write(p)


def write_elf(path):
    code, _ = build_program(use_relocs=False)
    ehdr_sz = 52
    phdr_sz = 32
    code_off = ehdr_sz + phdr_sz
    ehdr = struct.pack(
        ">4sBBBBB7sHHIIIIIHHHHHH",
        b"\x7fELF", 1, 2, 1, 0, 0, b"\x00" * 7,
        2, 20, 1, 0x02000000, ehdr_sz, 0, 0, ehdr_sz, phdr_sz, 1, 0, 0, 0,
    )
    phdr = struct.pack(
        ">IIIIIIII",
        1, code_off, 0x02000000, 0x02000000, len(code), len(code), 5, 4,
    )
    with open(path, "wb") as f:
        f.write(ehdr)
        f.write(phdr)
        f.write(code)


def main():
    if len(sys.argv) != 3:
        sys.exit("usage: mkwiiu.py OUT.rpx OUT.elf")
    os.makedirs(os.path.dirname(os.path.abspath(sys.argv[1])), exist_ok=True)
    write_rpx(sys.argv[1])
    write_elf(sys.argv[2])


if __name__ == "__main__":
    main()
