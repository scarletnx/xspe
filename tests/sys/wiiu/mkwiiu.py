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


def stb(rs, d, ra):
    return (38 << 26) | (rs << 21) | (ra << 16) | (d & 0xFFFF)


def stbu(rs, d, ra):
    return (39 << 26) | (rs << 21) | (ra << 16) | (d & 0xFFFF)


def lbz(rd, d, ra):
    return (34 << 26) | (rd << 21) | (ra << 16) | (d & 0xFFFF)


def lbzu(rd, d, ra):
    return (35 << 26) | (rd << 21) | (ra << 16) | (d & 0xFFFF)


def sth(rs, d, ra):
    return (44 << 26) | (rs << 21) | (ra << 16) | (d & 0xFFFF)


def lha(rd, d, ra):
    return (42 << 26) | (rd << 21) | (ra << 16) | (d & 0xFFFF)


def lwzx(rd, ra, rb):
    return (31 << 26) | (rd << 21) | (ra << 16) | (rb << 11) | (23 << 1)


def lfs(frt, d, ra):
    return (48 << 26) | (frt << 21) | (ra << 16) | (d & 0xFFFF)


def stfs(frs, d, ra):
    return (52 << 26) | (frs << 21) | (ra << 16) | (d & 0xFFFF)


def psq_l(frt, d, ra, w, i):
    return (56 << 26) | (frt << 21) | (ra << 16) | ((w & 1) << 15) | ((i & 7) << 12) | (d & 0xFFF)


def psq_st(frs, d, ra, w, i):
    return (60 << 26) | (frs << 21) | (ra << 16) | ((w & 1) << 15) | ((i & 7) << 12) | (d & 0xFFF)


def rlwimi(ra, rs, sh, mb, me):
    return (20 << 26) | (rs << 21) | (ra << 16) | ((sh & 31) << 11) | ((mb & 31) << 6) | ((me & 31) << 1)


def bdnz(rel_words):
    return (16 << 26) | (16 << 21) | ((rel_words * 4) & 0xFFFC)


def bl_rel(rel_words):
    return (18 << 26) | ((rel_words * 4) & 0x03FFFFFC) | 1


def mflr(rd):
    return mfspr(rd, 8)


def mtlr(rs):
    return (31 << 26) | (rs << 21) | (8 << 16) | (467 << 1)


def mtctr(rs):
    return (31 << 26) | (rs << 21) | (9 << 16) | (467 << 1)


def bctrl():
    return 0x4E800421


def xor(ra, rs, rb):
    return (31 << 26) | (rs << 21) | (ra << 16) | (rb << 11) | (316 << 1)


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
            relocs.append((len(insns), name, 10))
            emit(bl_placeholder())
        else:
            emit(li(0, cafe_id))
            emit(sc())

    def load_data_word(rd, name):
        relocs.append((len(insns), name, 6))   # R_PPC_ADDR16_HA
        emit(lis(rd, 0))
        relocs.append((len(insns), name, 4))   # R_PPC_ADDR16_LO
        emit(lwz(rd, 0, rd))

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
    # [16] Allocate framebuffer (64*48*4, 64) -> r30 (12000000h)
    # In RPX mode, call via .dimport_coreinit function pointer MEMAllocFromDefaultHeap.
    emit(li(3, 64 * 48 * 4))
    emit(li(4, 64))
    if use_relocs:
        load_data_word(12, "MEMAllocFromDefaultHeap")
        emit(mtctr(12))
        emit(bctrl())
    else:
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
    # [20] sentinel 600D600Dh (XORed with unknown .dimport_* word in RPX mode, proving 0)
    emit(lis(5, 0x600D))
    emit(ori(5, 5, 0x600D))
    if use_relocs:
        load_data_word(6, "__unk_data")
        emit(xor(5, 5, 6))
    emit(stw(5, 20, 31))
    # [24] r13 (sdaBase) and [28] r2 (sda2Base) from SHT_RPL_FILEINFO
    emit(stw(13, 24, 31))
    emit(stw(2, 28, 31))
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

    # Separate function imports (.fimport_coreinit, R_PPC_REL24) and data imports (.dimport_coreinit)
    fnames = []
    dnames = []
    for _, nm, rtype in relocs:
        if rtype == 10:
            if nm not in fnames:
                fnames.append(nm)
        else:
            if nm not in dnames:
                dnames.append(nm)

    # Section 2: SHT_RPL_IMPORTS (.fimport_coreinit, SHF_ALLOC | SHF_EXECINSTR)
    fimp_data = struct.pack(">II", len(fnames), 0) + b"coreinit.rpl\x00"
    # Section 3: SHT_RPL_IMPORTS (.dimport_coreinit, SHF_ALLOC only)
    dimp_data = struct.pack(">II", len(dnames), 0) + b"coreinit.rpl\x00"
    # Section 4: SHT_STRTAB
    strtab = bytearray(b"\x00")
    name_offs = {}
    for nm in fnames + dnames:
        name_offs[nm] = len(strtab)
        strtab.extend(nm.encode("ascii") + b"\x00")
    # Section 5: SHT_SYMTAB (index 0 null; fnames -> shndx=2; dnames -> shndx=3)
    symtab = bytearray(b"\x00" * 16)
    sym_idx = {}
    idx = 1
    for nm in fnames:
        sym_idx[nm] = idx
        symtab.extend(struct.pack(">IIIBBH", name_offs[nm], 0, 0, 0x12, 0, 2))
        idx += 1
    for nm in dnames:
        sym_idx[nm] = idx
        symtab.extend(struct.pack(">IIIBBH", name_offs[nm], 0, 0, 0x11, 0, 3))
        idx += 1
    # Section 6: SHT_RELA for section 1 (.text), zlib-compressed to exercise streaming RELA unpack
    rela = bytearray()
    for word_i, nm, rtype in relocs:
        # ADDR16_* relocs patch the low halfword (+2) of the big-endian PowerPC instruction
        r_off = 0x02000000 + word_i * 4 + (2 if rtype in (4, 5, 6) else 0)
        r_info = (sym_idx[nm] << 8) | rtype
        rela.extend(struct.pack(">III", r_off, r_info, 0))
    rela_z = struct.pack(">I", len(rela)) + zlib.compress(bytes(rela))
    # Section 7: SHT_RPL_FILEINFO (magic 0xCAFE0402, sdaBase 0x10568600, sda2Base 0x10008000)
    fileinfo = struct.pack(
        ">12I",
        0xCAFE0402, len(text_raw) + 0x1000, 0x20, 0, 0x100, 0, 4, 0, 0,
        0x10568600, 0x10008000, 0x00040000,
    )

    # Layout: ELF32 header (52) + 8 section headers (320) + payloads
    ehdr_sz = 52
    shnum = 8
    shoff = ehdr_sz
    cur = shoff + shnum * 40
    payloads = [b"", text_z, fimp_data, dimp_data, bytes(strtab), bytes(symtab), rela_z, fileinfo]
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
        # 2: .fimport_coreinit (SHT_RPL_IMPORTS, ALLOC|EXEC)
        struct.pack(">IIIIIIIIII", 0, 0x80000002, 0x6, 0, offsets[2], len(fimp_data), 0, 0, 4, 0),
        # 3: .dimport_coreinit (SHT_RPL_IMPORTS, ALLOC only)
        struct.pack(">IIIIIIIIII", 0, 0x80000002, 0x2, 0, offsets[3], len(dimp_data), 0, 0, 4, 0),
        # 4: .strtab (SHT_STRTAB)
        struct.pack(">IIIIIIIIII", 0, 3, 0, 0, offsets[4], len(strtab), 0, 0, 1, 0),
        # 5: .symtab (SHT_SYMTAB, sh_link=4)
        struct.pack(">IIIIIIIIII", 0, 2, 0, 0, offsets[5], len(symtab), 4, 1, 4, 16),
        # 6: .rela.text (SHT_RELA, RPL_ZLIB, sh_link=5, sh_info=1)
        struct.pack(">IIIIIIIIII", 0, 4, 0x08000000, 0, offsets[6], len(rela_z), 5, 1, 4, 12),
        # 7: SHT_RPL_FILEINFO
        struct.pack(">IIIIIIIIII", 0, 0x80000004, 0, 0, offsets[7], len(fileinfo), 0, 0, 4, 0),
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


def write_overlay_fixture(out_dir):
    """Create base/ and upd/ content dirs plus an ELF32 exercising --content / --update-content overlay."""
    base_dir = os.path.join(out_dir, "base")
    upd_dir = os.path.join(out_dir, "upd")
    os.makedirs(base_dir, exist_ok=True)
    os.makedirs(upd_dir, exist_ok=True)
    with open(os.path.join(base_dir, "over.bin"), "wb") as f:
        f.write(b"BASE")
    with open(os.path.join(base_dir, "onlybase.bin"), "wb") as f:
        f.write(b"ONLYBASE")
    with open(os.path.join(upd_dir, "over.bin"), "wb") as f:
        f.write(b"UPDATE!!")
    with open(os.path.join(out_dir, "escape.bin"), "wb") as f:
        f.write(b"NOPE")

    strings_base = 0x02000400
    strs = [
        b"/vol/content/over.bin\x00",
        b"/vol/content/onlybase.bin\x00",
        b"/vol/content/missing.bin\x00",
        b"/vol/content/../escape.bin\x00",
    ]
    s_addrs = []
    blob = bytearray()
    for s in strs:
        s_addrs.append(strings_base + len(blob))
        blob.extend(s)

    insns = []

    def emit(w):
        insns.append(w)

    def load_addr(rd, addr):
        emit(lis(rd, (addr >> 16) & 0xFFFF))
        emit(ori(rd, rd, addr & 0xFFFF))

    def call_id(cafe_id):
        emit(li(0, cafe_id))
        emit(sc())

    emit(mflr(0))
    emit(stwu(1, -32, 1))
    emit(stw(0, 36, 1))
    emit(lis(31, 0x1020))  # results at 0x10200000, scratch stat/fh/buf at 0x10200100..0x10200200

    # [0] FSGetStat("/vol/content/over.bin") -> 0; [4] stat.size -> 8 (update overrides 4-byte base)
    emit(li(3, 0))
    emit(li(4, 0))
    load_addr(5, s_addrs[0])
    emit(addi(6, 31, 0x100))
    emit(li(7, 0))
    call_id(137)
    emit(stw(3, 0, 31))
    emit(lwz(4, 0x110, 31))
    emit(stw(4, 4, 31))

    # [8] FSOpenFile + FSReadFile("/vol/content/over.bin") -> "UPDA" (0x55504441)
    emit(li(3, 0))
    emit(li(4, 0))
    load_addr(5, s_addrs[0])
    emit(li(6, 0))
    emit(addi(7, 31, 0x180))
    emit(li(8, 0))
    call_id(135)
    emit(lwz(8, 0x180, 31))
    emit(li(3, 0))
    emit(li(4, 0))
    emit(addi(5, 31, 0x200))
    emit(li(6, 1))
    emit(li(7, 8))
    emit(li(9, 0))
    emit(li(10, 0))
    call_id(139)
    emit(lwz(4, 0x200, 31))
    emit(stw(4, 8, 31))
    emit(li(3, 0))
    emit(li(4, 0))
    emit(lwz(5, 0x180, 31))
    emit(li(6, 0))
    call_id(136)

    # [12] FSGetStat("/vol/content/onlybase.bin") -> size 8; [16] FSReadFile -> "ONLY" (0x4F4E4C59)
    emit(li(3, 0))
    emit(li(4, 0))
    load_addr(5, s_addrs[1])
    emit(addi(6, 31, 0x100))
    emit(li(7, 0))
    call_id(137)
    emit(lwz(4, 0x110, 31))
    emit(stw(4, 12, 31))
    emit(li(3, 0))
    emit(li(4, 0))
    load_addr(5, s_addrs[1])
    emit(li(6, 0))
    emit(addi(7, 31, 0x180))
    emit(li(8, 0))
    call_id(135)
    emit(lwz(8, 0x180, 31))
    emit(li(3, 0))
    emit(li(4, 0))
    emit(addi(5, 31, 0x200))
    emit(li(6, 1))
    emit(li(7, 8))
    emit(li(9, 0))
    emit(li(10, 0))
    call_id(139)
    emit(lwz(4, 0x200, 31))
    emit(stw(4, 16, 31))
    emit(li(3, 0))
    emit(li(4, 0))
    emit(lwz(5, 0x180, 31))
    emit(li(6, 0))
    call_id(136)

    # [20] FSOpenFile("/vol/content/missing.bin") -> FS_STATUS_NOT_FOUND (0xFFFFFFFA)
    emit(li(3, 0))
    emit(li(4, 0))
    load_addr(5, s_addrs[2])
    emit(li(6, 0))
    emit(addi(7, 31, 0x180))
    emit(li(8, 0))
    call_id(135)
    emit(stw(3, 20, 31))

    # [24] FSOpenFile("/vol/content/../escape.bin") -> FS_STATUS_NOT_FOUND (0xFFFFFFFA)
    emit(li(3, 0))
    emit(li(4, 0))
    load_addr(5, s_addrs[3])
    emit(li(6, 0))
    emit(addi(7, 31, 0x180))
    emit(li(8, 0))
    call_id(135)
    emit(stw(3, 24, 31))

    emit(li(3, 0))
    emit(lwz(0, 36, 1))
    emit(addi(1, 1, 32))
    emit(mtlr(0))
    emit(blr())

    code = b"".join(struct.pack(">I", w) for w in insns)
    assert len(code) <= 0x400
    img = code + b"\x00" * (0x400 - len(code)) + bytes(blob)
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
        1, code_off, 0x02000000, 0x02000000, len(img), len(img), 5, 4,
    )
    with open(os.path.join(out_dir, "overlay.elf"), "wb") as f:
        f.write(ehdr)
        f.write(phdr)
        f.write(img)


def write_recmem_elf(out_dir):
    """Build a PowerPC ELF32 exercising Wii U native integer/FPR/PSQ/SPR ops and SMC code-watch."""
    os.makedirs(out_dir, exist_ok=True)
    insns = []

    def emit(w):
        insns.append(w)

    # First word at 0x02000000 is mflr r0 (0x7C0802A6); read back below via code-window load.
    emit(mflr(0))
    emit(stwu(1, -32, 1))
    emit(stw(0, 36, 1))
    emit(lis(31, 0x1020))

    # Seed MEM2 scratch data: [0x100]=0x12345678, [0x104]=0x8001 (half), [0x108]=1.5f, [0x110..0x114]=(2.0f,3.0f)
    emit(lis(3, 0x1234))
    emit(ori(3, 3, 0x5678))
    emit(stw(3, 0x100, 31))
    emit(li(3, -32767))  # 0xFFFF8001 -> low 16 bits 0x8001
    emit(sth(3, 0x104, 31))
    emit(lis(3, 0x3FC0))
    emit(stw(3, 0x108, 31))
    emit(lis(3, 0x4000))
    emit(stw(3, 0x110, 31))
    emit(lis(3, 0x4040))
    emit(stw(3, 0x114, 31))

    # Tight 64-iteration loop hitting native lwz, stw, lbzu, stbu, lwzx, lfs, stfs, psq_l, psq_st, mtctr/bdnz
    emit(li(3, 64))
    emit(mtctr(3))
    emit(li(4, 0x100))
    emit(addi(5, 31, 0x17F))
    emit(addi(6, 31, 0x1BF))
    loop_start = len(insns)
    emit(lwzx(7, 31, 4))
    emit(stw(7, 0x120, 31))
    emit(lbzu(8, 1, 5))
    emit(stbu(8, 1, 6))
    emit(lfs(1, 0x108, 31))
    emit(stfs(1, 0x128, 31))
    emit(psq_l(2, 0x110, 31, 0, 0))
    emit(psq_st(2, 0x130, 31, 0, 0))
    emit(bdnz(loop_start - len(insns)))

    # [0] 0x12345678, [4] 0xFFFF8001 (lha sign-ext), [8] 0x3FC00000 (lfs/stfs), [12..16] 0x40000000 / 0x40400000 (psq)
    emit(lwz(3, 0x120, 31))
    emit(stw(3, 0, 31))
    emit(lha(3, 0x104, 31))
    emit(stw(3, 4, 31))
    emit(lwz(3, 0x128, 31))
    emit(stw(3, 8, 31))
    emit(lwz(3, 0x130, 31))
    emit(stw(3, 12, 31))
    emit(lwz(3, 0x134, 31))
    emit(stw(3, 16, 31))

    # [20] Overlay arena (0xA0000000) native store + load -> 0xCAFEBABE
    emit(lis(9, 0xA000))
    emit(lis(3, 0xCAFE))
    emit(ori(3, 3, 0xBABE))
    emit(stw(3, 0, 9))
    emit(lwz(4, 0, 9))
    emit(stw(4, 20, 31))

    # [24] Code-window load from 0x02000000 -> 0x7C0802A6 (mflr r0)
    emit(lis(10, 0x0200))
    emit(lwz(4, 0, 10))
    emit(stw(4, 24, 31))

    # [28] Self-modifying code at 0x02000200: call -> 0x1111, patch to li r3, 0x2222, call -> 0x2222 => 0x11112222
    helper_word = 0x200 // 4
    emit(bl_rel(helper_word - len(insns)))
    emit(mr(14, 3))
    emit(lis(3, 0x3860))
    emit(ori(3, 3, 0x2222))
    emit(stw(3, 0x200, 10))
    emit(bl_rel(helper_word - len(insns)))
    emit(rlwimi(3, 14, 16, 0, 15))
    emit(stw(3, 28, 31))

    emit(li(3, 0))
    emit(lwz(0, 36, 1))
    emit(addi(1, 1, 32))
    emit(mtlr(0))
    emit(blr())

    assert len(insns) <= helper_word
    while len(insns) < helper_word:
        insns.append(0x60000000)  # nop
    # Helper at 0x02000200: li r3, 0x1111; blr
    insns.append(li(3, 0x1111))
    insns.append(blr())

    code = b"".join(struct.pack(">I", w) for w in insns)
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
    with open(os.path.join(out_dir, "recmem.elf"), "wb") as f:
        f.write(ehdr)
        f.write(phdr)
        f.write(code)


def main():
    if len(sys.argv) not in (3, 4):
        sys.exit("usage: mkwiiu.py OUT.rpx OUT.elf [OVERLAY_DIR]")
    os.makedirs(os.path.dirname(os.path.abspath(sys.argv[1])), exist_ok=True)
    write_rpx(sys.argv[1])
    write_elf(sys.argv[2])
    if len(sys.argv) == 4:
        write_overlay_fixture(sys.argv[3])
        write_recmem_elf(sys.argv[3])


if __name__ == "__main__":
    main()
