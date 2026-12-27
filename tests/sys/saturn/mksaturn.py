#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Generate a raw big-endian SH-2 binary and a big-endian SH-2 ELF32 for Saturn kit tests."""

import os
import struct
import sys


def mov_l_pc(rn, disp_words):
    return 0xD000 | (rn << 8) | (disp_words & 0xFF)


def mov_w_pc(rn, disp_words):
    return 0x9000 | (rn << 8) | (disp_words & 0xFF)


def mov_imm(rn, imm8):
    return 0xE000 | (rn << 8) | (imm8 & 0xFF)


def mov_b_load(rn, rm):
    return 0x6000 | (rn << 8) | (rm << 4)


def mov_w_load(rn, rm):
    return 0x6001 | (rn << 8) | (rm << 4)


def mov_l_load(rn, rm):
    return 0x6002 | (rn << 8) | (rm << 4)


def mov_l_load_postinc(rn, rm):
    return 0x6006 | (rn << 8) | (rm << 4)


def mov_l_load_disp(rn, rm, disp4):
    return 0x5000 | (rn << 8) | (rm << 4) | (disp4 & 0xF)


def mov_l_load_r0(rn, rm):
    return 0x000E | (rn << 8) | (rm << 4)


def mov_l_store(rn, rm):
    return 0x2002 | (rn << 8) | (rm << 4)


def mov_l_store_predec(rn, rm):
    return 0x2006 | (rn << 8) | (rm << 4)


def mov_l_store_r0(rn, rm):
    return 0x0006 | (rn << 8) | (rm << 4)


def mov_w_store(rn, rm):
    return 0x2001 | (rn << 8) | (rm << 4)


def mov_l_store_disp(rn, rm, disp4):
    return 0x1000 | (rn << 8) | (rm << 4) | (disp4 & 0xF)


def ldc_gbr(rm):
    return 0x401E | (rm << 8)


def mov_b_store_gbr(disp8):
    return 0xC000 | (disp8 & 0xFF)


def mov_b_load_gbr(disp8):
    return 0xC400 | (disp8 & 0xFF)


def or_b_r0gbr(imm8):
    return 0xCF00 | (imm8 & 0xFF)


def cmp_eq(rn, rm):
    return 0x3000 | (rn << 8) | (rm << 4)


def bf(disp8):
    return 0x8B00 | (disp8 & 0xFF)


def bra(disp12):
    return 0xA000 | (disp12 & 0x0FFF)


def add_imm(rn, imm8):
    return 0x7000 | (rn << 8) | (imm8 & 0xFF)


def add_reg(rn, rm):
    return 0x300C | (rn << 8) | (rm << 4)


def xor_reg(rn, rm):
    return 0x200A | (rn << 8) | (rm << 4)


def shll2(rn):
    return 0x4008 | (rn << 8)


def shlr(rn):
    return 0x4001 | (rn << 8)


def dt(rn):
    return 0x4010 | (rn << 8)


def bf_s(disp8):
    return 0x8F00 | (disp8 & 0xFF)


def bsr(disp12):
    return 0xB000 | (disp12 & 0x0FFF)


def mov_b_store(rn, rm):
    return 0x2000 | (rn << 8) | (rm << 4)


RTS = 0x000B
SLEEP = 0x001B
NOP = 0x0009


def build_saturn_prog():
    """Assemble a small self-contained SH-2 program at 06004000h:
    - Reads SCU VER (4) -> [06020000h]
    - Runs SH7604 DIVU (100 / 7 = 14 rem 2) -> [06020004h], [06020008h]
    - Writes VDP2 back-screen blue (#xFC00) and TVMD=#x8000 (320x224)
    - Writes a 2-command VDP1 list (Red polygon + End) to VDP1 VRAM and triggers PTMR=1
    - Stores sentinel 600D600Dh at [0602000Ch] and sleeps.
    """
    code = []
    fixups_l = []
    fixups_w = []

    def emit(w):
        code.append(w)

    def load_l(rn, name):
        fixups_l.append((len(code), rn, name))
        emit(0)

    def load_w(rn, name):
        fixups_w.append((len(code), rn, name))
        emit(0)

    load_l(10, "out")
    # [0] SCU VER
    load_l(1, "scuver")
    emit(mov_l_load(2, 1))
    emit(mov_l_store_disp(10, 2, 0))
    # [4],[8] DIVU 100 / 7
    load_l(1, "dvsr")
    emit(mov_imm(2, 7))
    emit(mov_l_store(1, 2))
    load_l(1, "dvdnt")
    emit(mov_imm(2, 100))
    emit(mov_l_store(1, 2))
    load_l(1, "dvdntl")
    emit(mov_l_load(2, 1))
    emit(mov_l_store_disp(10, 2, 1))
    load_l(1, "dvdnth")
    emit(mov_l_load(2, 1))
    emit(mov_l_store_disp(10, 2, 2))
    # VDP2 blue back screen + TVMD=8000h
    load_l(1, "v2vram")
    load_w(2, "w_blue")
    emit(mov_w_store(1, 2))
    load_l(1, "tvmd")
    load_w(2, "w_disp")
    emit(mov_w_store(1, 2))
    # VDP1 cmd 0 (Red Polygon 20..120, 20..100) + cmd 1 (End) directly in VDP1 VRAM
    load_l(1, "v1vram")
    load_l(2, "c0_w0")
    emit(mov_l_store_disp(1, 2, 0))
    load_l(2, "c0_col")
    emit(mov_l_store_disp(1, 2, 1))
    load_l(2, "c0_xy0")
    emit(mov_l_store_disp(1, 2, 3))
    load_l(2, "c0_xy1")
    emit(mov_l_store_disp(1, 2, 4))
    load_l(2, "c0_xy2")
    emit(mov_l_store_disp(1, 2, 5))
    load_l(2, "c0_xy3")
    emit(mov_l_store_disp(1, 2, 6))
    load_l(2, "c1_end")
    emit(mov_l_store_disp(1, 2, 8))
    # Trigger VDP1 PTMR = 1 and manual swap FBCR = 3 (FCM=1, FCT=1) at VBlank-out
    load_l(1, "ptmr")
    emit(mov_imm(2, 1))
    emit(mov_w_store(1, 2))
    load_l(1, "fbcr")
    emit(mov_imm(2, 3))
    emit(mov_w_store(1, 2))
    # [12] sentinel 600D600Dh
    load_l(2, "good")
    emit(mov_l_store_disp(10, 2, 3))
    # spin: sleep; bra spin; nop
    emit(SLEEP)
    emit(bra(-3))
    emit(NOP)

    if len(code) & 1:
        emit(NOP)

    longs = {
        "out": 0x06020000,
        "scuver": 0x25FE00C8,
        "dvsr": 0xFFFFFF00,
        "dvdnt": 0xFFFFFF04,
        "dvdnth": 0xFFFFFF10,
        "dvdntl": 0xFFFFFF14,
        "v2vram": 0x25E00000,
        "tvmd": 0x25F80000,
        "v1vram": 0x25C00000,
        "fbcr": 0x25D00002,
        "ptmr": 0x25D00004,
        "c0_w0": 0x00040000,
        "c0_col": 0x0000801F,
        "c0_xy0": (20 << 16) | 20,
        "c0_xy1": (120 << 16) | 20,
        "c0_xy2": (120 << 16) | 100,
        "c0_xy3": (20 << 16) | 100,
        "c1_end": 0x80000000,
        "good": 0x600D600D,
    }
    words = {
        "w_blue": 0xFC00,
        "w_disp": 0x8000,
    }

    pool_off = {}
    for k, v in longs.items():
        pool_off[k] = len(code) * 2
        code.append((v >> 16) & 0xFFFF)
        code.append(v & 0xFFFF)
    for k, v in words.items():
        pool_off[k] = len(code) * 2
        code.append(v & 0xFFFF)

    for idx, rn, name in fixups_l:
        pc = idx * 2
        base = (pc + 4) & ~3
        disp = (pool_off[name] - base) // 4
        assert 0 <= disp <= 255
        code[idx] = mov_l_pc(rn, disp)
    for idx, rn, name in fixups_w:
        pc = idx * 2
        disp = (pool_off[name] - (pc + 4)) // 2
        assert 0 <= disp <= 255
        code[idx] = mov_w_pc(rn, disp)

    return b"".join(struct.pack(">H", w) for w in code)


def write_elf(path, code):
    ehdr_sz = 52
    phdr_sz = 32
    code_off = ehdr_sz + phdr_sz
    ehdr = struct.pack(
        ">4sBBBBB7sHHIIIIIHHHHHH",
        b"\x7fELF", 1, 2, 1, 0, 0, b"\x00" * 7,
        2, 42, 1, 0x06004000, ehdr_sz, 0, 0, ehdr_sz, phdr_sz, 1, 0, 0, 0,
    )
    phdr = struct.pack(
        ">IIIIIIII",
        1, code_off, 0x06004000, 0x06004000, len(code), len(code), 5, 4,
    )
    with open(path, "wb") as f:
        f.write(ehdr)
        f.write(phdr)
        f.write(code)


def make_mode1_sector(fad, payload):
    """Wrap up to 2048 user bytes in a 2352-byte CD-ROM Mode 1 sector."""
    sec = bytearray(2352)
    sec[0:12] = b"\x00" + b"\xff" * 10 + b"\x00"
    m = fad // (60 * 75)
    s = (fad // 75) % 60
    f = fad % 75
    sec[12] = ((m // 10) << 4) | (m % 10)
    sec[13] = ((s // 10) << 4) | (s % 10)
    sec[14] = ((f // 10) << 4) | (f % 10)
    sec[15] = 1
    sec[16:16 + len(payload)] = payload
    return bytes(sec)


def make_iso_dir_rec(lba, size, flags, name):
    nlen = len(name)
    rlen = 33 + nlen + (0 if (nlen & 1) else 1)
    rec = bytearray(rlen)
    rec[0] = rlen
    struct.pack_into("<I", rec, 2, lba)
    struct.pack_into(">I", rec, 6, lba)
    struct.pack_into("<I", rec, 10, size)
    struct.pack_into(">I", rec, 14, size)
    rec[25] = flags
    rec[28:32] = b"\x01\x00\x00\x01"
    rec[32] = nlen
    rec[33:33 + nlen] = name
    return bytes(rec)


def write_saturn_disc(cue_path, code):
    """Write a synthetic Mode 1 Saturn .cue + .bin with IP.BIN, ISO 9660 PVD, root dir, and 1st Read File."""
    bin_path = os.path.splitext(cue_path)[0] + "_disc.bin"
    bin_name = os.path.basename(bin_path)
    total_secs = 24
    sectors = [bytearray(2048) for _ in range(total_secs)]
    # Sector 0 (FAD 150): IP.BIN header
    ip = sectors[0]
    ip[0:16] = b"SEGA SEGASATURN "
    ip[16:32] = b"SEGA ENTERPRISES"
    ip[0x40:0x4A] = b"U         "
    struct.pack_into(">I", ip, 0xE0, 0x1000)      # IP size
    struct.pack_into(">I", ip, 0xE8, 0x06002000)  # Master SP
    struct.pack_into(">I", ip, 0xEC, 0x06001000)  # Slave SP
    struct.pack_into(">I", ip, 0xF0, 0x06004000)  # 1st Read File load address
    # Sector 16 (FAD 166): ISO 9660 Primary Volume Descriptor
    pvd = sectors[16]
    pvd[0] = 1
    pvd[1:6] = b"CD001"
    pvd[6] = 1
    struct.pack_into("<I", pvd, 80, total_secs)
    struct.pack_into(">I", pvd, 84, total_secs)
    struct.pack_into("<H", pvd, 128, 2048)
    struct.pack_into(">H", pvd, 130, 2048)
    root_rec = make_iso_dir_rec(18, 2048, 2, b"\x00")
    pvd[156:156 + len(root_rec)] = root_rec
    # Sector 18 (FAD 168): Root directory with '.', '..', and 1st Read File at LBA 20
    rdir = sectors[18]
    r0 = make_iso_dir_rec(18, 2048, 2, b"\x00")
    r1 = make_iso_dir_rec(18, 2048, 2, b"\x01")
    r2 = make_iso_dir_rec(20, len(code), 0, b"0TEST.BIN;1")
    rdir[0:len(r0)] = r0
    rdir[len(r0):len(r0) + len(r1)] = r1
    rdir[len(r0) + len(r1):len(r0) + len(r1) + len(r2)] = r2
    # Sector 20+ (FAD 170+): 1st Read File
    for i in range(0, len(code), 2048):
        chunk = code[i:i + 2048]
        sectors[20 + i // 2048][0:len(chunk)] = chunk
    with open(bin_path, "wb") as f:
        for lba, payload in enumerate(sectors):
            f.write(make_mode1_sector(150 + lba, payload))
    with open(cue_path, "w", encoding="ascii") as f:
        f.write(f'FILE "{bin_name}" BINARY\n')
        f.write("  TRACK 01 MODE1/2352\n")
        f.write("    INDEX 01 00:00:00\n")


def build_saturn_rec_prog():
    """Assemble a dual-SH-2 recompiler parity test at 06004000h:
    - Master SH-2 runs an ALU/shift/delayed-branch loop (4096 iters) -> [06020000h]
    - Self-modifying code: calls smc_fn (returns 11h) -> [06020004h], patches it to 5Ah,
      calls smc_fn again (returns 5Ah) -> [06020008h]
    - Starts Slave SH-2 via SMPC SSHON (06000250h -> slave_fn); Slave runs an ALU/delayed-branch
      loop (1024 iters) natively and stores its accumulator -> [0602000Ch]
    """
    code = []
    fixups_l = []

    def emit(w):
        code.append(w)

    def load_l(rn, name):
        fixups_l.append((len(code), rn, name))
        emit(0)

    # Master SH-2 loop (4096 iterations)
    load_l(1, "m_count")
    emit(mov_imm(2, 1))
    emit(mov_imm(3, 3))
    load_l(10, "out")
    m_loop = len(code)
    emit(add_reg(2, 3))
    emit(xor_reg(2, 1))
    emit(shll2(3))
    emit(shlr(3))
    emit(dt(1))
    emit(bf_s(m_loop - (len(code) + 2)))
    emit(add_imm(2, 1))  # delay slot
    emit(mov_l_store_disp(10, 2, 0))
    # SMC call #1 (returns 0x11)
    bsr1 = len(code)
    emit(0)
    emit(NOP)
    emit(mov_l_store_disp(10, 0, 1))
    # Patch smc_fn: mov #0x11, r0 -> mov #0x5A, r0 (E05A)
    load_l(4, "smc_addr")
    load_l(5, "smc_new")
    emit(mov_w_store(4, 5))
    # SMC call #2 (returns 0x5A)
    bsr2 = len(code)
    emit(0)
    emit(NOP)
    emit(mov_l_store_disp(10, 0, 2))
    # Start Slave SH-2 at slave_fn via HLE vector 06000250h + SMPC SSHON (02h -> 2010001Fh)
    load_l(4, "s_vec")
    load_l(5, "slave_addr")
    emit(mov_l_store(4, 5))
    load_l(4, "smpc_cmd")
    emit(mov_imm(5, 2))
    emit(mov_b_store(4, 5))
    # Master spins until instruction limit while Slave completes its native loop
    m_spin = len(code)
    emit(bra(m_spin - (len(code) + 2)))
    emit(NOP)

    # smc_fn:
    smc_idx = len(code)
    emit(mov_imm(0, 0x11))
    emit(RTS)
    emit(NOP)

    # slave_fn (runs on Slave SH-2):
    slave_idx = len(code)
    load_l(1, "s_count")
    emit(mov_imm(2, 7))
    emit(mov_imm(3, 5))
    load_l(10, "out")
    s_loop = len(code)
    emit(add_reg(2, 3))
    emit(xor_reg(2, 1))
    emit(shll2(3))
    emit(shlr(3))
    emit(dt(1))
    emit(bf_s(s_loop - (len(code) + 2)))
    emit(add_imm(2, 2))  # delay slot
    emit(mov_l_store_disp(10, 2, 3))
    emit(SLEEP)
    s_spin = len(code)
    emit(bra(s_spin - (len(code) + 2)))
    emit(NOP)

    code[bsr1] = bsr(smc_idx - (bsr1 + 2))
    code[bsr2] = bsr(smc_idx - (bsr2 + 2))

    if len(code) & 1:
        emit(NOP)

    longs = {
        "m_count": 4096,
        "s_count": 1024,
        "out": 0x06020000,
        "smc_addr": 0x06004000 + smc_idx * 2,
        "smc_new": 0x0000E05A,
        "s_vec": 0x06000250,
        "slave_addr": 0x06004000 + slave_idx * 2,
        "smpc_cmd": 0x2010001F,
    }
    pool_off = {}
    for k, v in longs.items():
        pool_off[k] = len(code) * 2
        code.append((v >> 16) & 0xFFFF)
        code.append(v & 0xFFFF)

    for idx, rn, name in fixups_l:
        pc = idx * 2
        base = (pc + 4) & ~3
        disp = (pool_off[name] - base) // 4
        assert 0 <= disp <= 255
        code[idx] = mov_l_pc(rn, disp)

    return b"".join(struct.pack(">H", w) for w in code)


def build_saturn_wram_prog():
    """Assemble a Saturn Step 3 WRAM-H/WRAM-L guarded direct load/store test at 06004000h:
    - [06020000h..08h] WRAM-H cache-through (26021000h) B/W/L stores read via cached (06021000h) with sign-ext
    - [0602000Ch..14h] WRAM-L cache-through (20201000h) B/W/L stores read via cached (00201000h) with sign-ext
    - [06020018h]      512-iter native WRAM-L <-> WRAM-H copy/accumulate checksum (tests bounds-safe store watch)
    - [0602001Ch]      GBR-relative + OR.B @(R0,GBR) + stack @-Rn/@Rm+ round-trip
    - [06020020h..28h] Trap fallback: DIVU (144/9=16), SCU VER (4), Cache-as-RAM (C0000000h), misaligned word/long
    - [0602002Ch]      Packed SMC results: 11h -> cached 06xxxxxx patch 22h -> cache-through 26xxxxxx patch 33h
    - [06020030h..34h] Cross-CPU SMC: Slave calls target (44h), Master patches via 26xxxxxx -> Slave gets 77h
    """
    code = []
    fixups_l = []
    fixups_w = []

    def emit(w):
        code.append(w)

    def load_l(rn, name):
        fixups_l.append((len(code), rn, name))
        emit(0)

    def load_w(rn, name):
        fixups_w.append((len(code), rn, name))
        emit(0)

    load_l(10, "out")

    # 1) WRAM-H mirror B/W/L store via 26021000h, load via 06021000h (sign-extending B and W)
    load_l(1, "wh_ct")
    load_l(2, "wh_c")
    emit(mov_imm(3, 0x81))
    emit(mov_b_store(1, 3))           # [26021000] = 81h
    emit(add_imm(1, 2))
    load_w(3, "w_8002")
    emit(mov_w_store(1, 3))           # [26021002] = 8002h
    emit(add_imm(1, 2))
    load_l(3, "l_cafe")
    emit(mov_l_store(1, 3))           # [26021004] = CAFEBABEh
    emit(mov_b_load(4, 2))            # -> FFFFFF81h
    emit(mov_l_store_disp(10, 4, 0))
    emit(add_imm(2, 2))
    emit(mov_w_load(4, 2))            # -> FFFF8002h
    emit(mov_l_store_disp(10, 4, 1))
    emit(add_imm(2, 2))
    emit(mov_l_load(4, 2))            # -> CAFEBABEh
    emit(mov_l_store_disp(10, 4, 2))

    # 2) WRAM-L mirror B/W/L store via 20201000h, load via 00201000h (bounds-safe store watch!)
    load_l(1, "wl_ct")
    load_l(2, "wl_c")
    emit(mov_imm(3, 0x83))
    emit(mov_b_store(1, 3))           # [20201000] = 83h
    emit(add_imm(1, 2))
    load_w(3, "w_8004")
    emit(mov_w_store(1, 3))           # [20201002] = 8004h
    emit(add_imm(1, 2))
    load_l(3, "l_1234")
    emit(mov_l_store(1, 3))           # [20201004] = 12345678h
    emit(mov_b_load(4, 2))            # -> FFFFFF83h
    emit(mov_l_store_disp(10, 4, 3))
    emit(add_imm(2, 2))
    emit(mov_w_load(4, 2))            # -> FFFF8004h
    emit(mov_l_store_disp(10, 4, 4))
    emit(add_imm(2, 2))
    emit(mov_l_load(4, 2))            # -> 12345678h
    emit(mov_l_store_disp(10, 4, 5))

    # 3) 512-iteration WRAM-L store + WRAM-H store + load/accumulate loop (native loads & stores!)
    load_l(1, "loop_n")
    load_l(2, "wl_buf")
    load_l(3, "wh_buf")
    emit(mov_imm(0, 0))               # R0 = byte offset (0, 4, 8, ...)
    emit(mov_imm(5, 0))               # R5 = accumulator
    emit(mov_imm(6, 1))               # R6 = running value
    w_loop = len(code)
    emit(mov_l_store_r0(2, 6))        # WRAM-L[R0] = R6 (native store, outside WRAM-H code-watch!)
    emit(mov_l_load_r0(7, 2))         # R7 = WRAM-L[R0] (native load)
    emit(add_reg(7, 1))
    emit(mov_l_store_r0(3, 7))        # WRAM-H[R0] = R7 (native store, checks WRAM-H code-watch!)
    emit(mov_l_load_r0(8, 3))         # R8 = WRAM-H[R0] (native load)
    emit(add_reg(5, 8))
    emit(add_imm(6, 3))
    emit(dt(1))
    emit(bf_s(w_loop - (len(code) + 2)))
    emit(add_imm(0, 4))               # delay slot: R0 += 4 (0..2044)
    emit(mov_l_store_disp(10, 5, 6))  # [06020018] = checksum

    # 4) GBR-relative + OR.B @(R0,GBR) + stack @-R15 / @R15+
    load_l(1, "wh_gbr")
    emit(ldc_gbr(1))
    emit(mov_imm(0, 0x25))
    emit(mov_b_store_gbr(0))          # [GBR+0] = 25h
    emit(mov_imm(0, 0))
    emit(or_b_r0gbr(0x50))            # [GBR+0] |= 50h -> 75h
    emit(mov_b_load_gbr(0))           # R0 = 75h
    load_l(15, "stack_top")
    emit(mov_l_store_predec(15, 0))   # push 75h
    emit(mov_imm(0, 0))
    emit(mov_l_load_postinc(4, 15))   # pop -> R4 = 75h
    emit(mov_l_store_disp(10, 4, 7))  # [0602001C] = 75h

    # 5) Trap fallbacks: DIVU (144/9=16), SCU VER (4), Cache-as-RAM (C0000000h), misaligned W/L
    load_l(1, "dvsr")
    emit(mov_imm(2, 9))
    emit(mov_l_store(1, 2))
    load_l(1, "dvdnt")
    load_l(2, "l_144")
    emit(mov_l_store(1, 2))
    load_l(1, "dvdntl")
    emit(mov_l_load(4, 1))            # R4 = 16
    load_l(1, "scuver")
    emit(mov_l_load(5, 1))            # R5 = 4
    emit(shll2(4))
    emit(shll2(4))
    emit(add_reg(4, 5))               # R4 = (16 << 4) + 4 = 0x104
    emit(mov_l_store_disp(10, 4, 8))  # [06020020] = 0x00000104

    load_l(1, "cram")
    load_l(2, "l_55aa")
    emit(mov_l_store(1, 2))           # [C0000000] = 55AA33CC (traps to sat-write32)
    emit(mov_l_load(4, 1))            # traps to sat-read32
    emit(mov_l_store_disp(10, 4, 9))  # [06020024] = 55AA33CC

    # Misaligned reads in WRAM-H: [06021004] = CAFEBABE -> W at 06021005 (FEBA), L at 06021006 (BABE0000)
    load_l(1, "wh_mis_w")
    emit(mov_w_load(4, 1))            # misaligned word load -> traps to interpreter
    load_l(1, "wh_mis_l")
    emit(mov_l_load(5, 1))            # misaligned long load -> traps to interpreter
    emit(xor_reg(4, 5))
    emit(mov_l_store_disp(10, 4, 10)) # [06020028] = misaligned xor result

    # 6) SMC via cached (06xxxxxx) AND cache-through (26xxxxxx) stores
    bsr1 = len(code)
    emit(0)
    emit(NOP)
    emit(add_reg(9, 0))               # R9 starts 0 -> 0x11
    load_l(4, "smc_c")
    load_w(5, "w_e022")
    emit(mov_w_store(4, 5))           # patch via cached 06xxxxxx -> mov #0x22, r0
    bsr2 = len(code)
    emit(0)
    emit(NOP)
    emit(shll2(9))
    emit(shll2(9))
    emit(shll2(9))
    emit(shll2(9))                    # R9 <<= 8 -> 0x1100
    emit(add_reg(9, 0))               # -> 0x1122
    load_l(4, "smc_ct")
    load_w(5, "w_e033")
    emit(mov_w_store(4, 5))           # patch via cache-through 26xxxxxx -> mov #0x33, r0
    bsr3 = len(code)
    emit(0)
    emit(NOP)
    emit(shll2(9))
    emit(shll2(9))
    emit(shll2(9))
    emit(shll2(9))                    # R9 <<= 8 -> 0x112200
    emit(add_reg(9, 0))               # -> 0x112233
    emit(mov_l_store_disp(10, 9, 11)) # [0602002C] = 0x00112233

    # 7) Dual SH-2 cross-CPU WRAM-H code invalidation
    load_l(4, "s_vec")
    load_l(5, "slave_addr")
    emit(mov_l_store(4, 5))
    load_l(4, "smpc_cmd")
    emit(mov_imm(5, 2))
    emit(mov_b_store(4, 5))           # SSHON
    # Wait until Slave stores 0x44 to [06020030]
    emit(mov_imm(6, 0x44))
    m_wait1 = len(code)
    emit(mov_l_load_disp(7, 10, 12))  # R7 = [06020030]
    emit(cmp_eq(7, 6))
    emit(bf(m_wait1 - (len(code) + 2)))
    # Patch slave_target via cache-through 26xxxxxx store to return 0x77
    load_l(4, "stgt_ct")
    load_w(5, "w_e077")
    emit(mov_w_store(4, 5))
    # Signal Slave via [06020038] = 1
    emit(mov_imm(5, 1))
    emit(mov_l_store_disp(10, 5, 14))
    # Wait until Slave stores 0x77 to [06020034]
    emit(mov_imm(6, 0x77))
    m_wait2 = len(code)
    emit(mov_l_load_disp(7, 10, 13))  # R7 = [06020034]
    emit(cmp_eq(7, 6))
    emit(bf(m_wait2 - (len(code) + 2)))
    emit(SLEEP)
    m_spin = len(code)
    emit(bra(m_spin - (len(code) + 2)))
    emit(NOP)

    # smc_fn:
    smc_idx = len(code)
    emit(mov_imm(0, 0x11))
    emit(RTS)
    emit(NOP)

    # slave_target:
    stgt_idx = len(code)
    emit(mov_imm(0, 0x44))
    emit(RTS)
    emit(NOP)

    # slave_fn:
    slave_idx = len(code)
    load_l(10, "out")
    s_bsr1 = len(code)
    emit(0)
    emit(NOP)
    emit(mov_l_store_disp(10, 0, 12)) # [06020030] = 0x44
    emit(mov_imm(6, 1))
    s_wait = len(code)
    emit(mov_l_load_disp(7, 10, 14))  # R7 = [06020038]
    emit(cmp_eq(7, 6))
    emit(bf(s_wait - (len(code) + 2)))
    s_bsr2 = len(code)
    emit(0)
    emit(NOP)
    emit(mov_l_store_disp(10, 0, 13)) # [06020034] = 0x77
    emit(SLEEP)
    s_spin = len(code)
    emit(bra(s_spin - (len(code) + 2)))
    emit(NOP)

    code[bsr1] = bsr(smc_idx - (bsr1 + 2))
    code[bsr2] = bsr(smc_idx - (bsr2 + 2))
    code[bsr3] = bsr(smc_idx - (bsr3 + 2))
    code[s_bsr1] = bsr(stgt_idx - (s_bsr1 + 2))
    code[s_bsr2] = bsr(stgt_idx - (s_bsr2 + 2))

    if len(code) & 1:
        emit(NOP)

    longs = {
        "out": 0x06020000,
        "wh_ct": 0x26021000,
        "wh_c": 0x06021000,
        "wl_ct": 0x20201000,
        "wl_c": 0x00201000,
        "l_cafe": 0xCAFEBABE,
        "l_1234": 0x12345678,
        "loop_n": 512,
        "wl_buf": 0x00202000,
        "wh_buf": 0x06022000,
        "wh_gbr": 0x06021100,
        "stack_top": 0x06021200,
        "dvsr": 0xFFFFFF00,
        "dvdnt": 0xFFFFFF04,
        "dvdntl": 0xFFFFFF14,
        "l_144": 144,
        "scuver": 0x25FE00C8,
        "cram": 0xC0000000,
        "l_55aa": 0x55AA33CC,
        "wh_mis_w": 0x06021005,
        "wh_mis_l": 0x06021006,
        "smc_c": 0x06004000 + smc_idx * 2,
        "smc_ct": 0x26004000 + smc_idx * 2,
        "s_vec": 0x06000250,
        "slave_addr": 0x06004000 + slave_idx * 2,
        "smpc_cmd": 0x2010001F,
        "stgt_ct": 0x26004000 + stgt_idx * 2,
    }
    words = {
        "w_8002": 0x8002,
        "w_8004": 0x8004,
        "w_e022": 0xE022,
        "w_e033": 0xE033,
        "w_e077": 0xE077,
    }

    pool_off = {}
    for k, v in longs.items():
        pool_off[k] = len(code) * 2
        code.append((v >> 16) & 0xFFFF)
        code.append(v & 0xFFFF)
    for k, v in words.items():
        pool_off[k] = len(code) * 2
        code.append(v & 0xFFFF)

    for idx, rn, name in fixups_l:
        pc = idx * 2
        base = (pc + 4) & ~3
        disp = (pool_off[name] - base) // 4
        assert 0 <= disp <= 255, f"long fixup {name}: disp={disp}"
        code[idx] = mov_l_pc(rn, disp)
    for idx, rn, name in fixups_w:
        pc = idx * 2
        disp = (pool_off[name] - (pc + 4)) // 2
        assert 0 <= disp <= 255, f"word fixup {name}: disp={disp}"
        code[idx] = mov_w_pc(rn, disp)

    return b"".join(struct.pack(">H", w) for w in code)


def main():
    if len(sys.argv) not in (3, 4, 5, 6):
        sys.exit("usage: mksaturn.py OUT.bin OUT.elf [OUT.cue [OUT_rec.bin [OUT_wram.bin]]]")
    os.makedirs(os.path.dirname(os.path.abspath(sys.argv[1])), exist_ok=True)
    code = build_saturn_prog()
    with open(sys.argv[1], "wb") as f:
        f.write(code)
    write_elf(sys.argv[2], code)
    if len(sys.argv) >= 4:
        write_saturn_disc(sys.argv[3], code)
    if len(sys.argv) >= 5:
        with open(sys.argv[4], "wb") as f:
            f.write(build_saturn_rec_prog())
    if len(sys.argv) >= 6:
        with open(sys.argv[5], "wb") as f:
            f.write(build_saturn_wram_prog())


if __name__ == "__main__":
    main()
