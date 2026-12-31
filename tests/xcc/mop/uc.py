#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
# uc.py ELF [ARG...]: run a static executable of tools/cbcaot/machs.lisp in Unicorn (its Python module), the Linux system
# calls it makes served here; ends with the program's status
import sys, struct, time
from calls import *
from unicorn import *
from unicorn import s390x_const as zc, x86_const as xc, sparc_const as sc, riscv_const as rv, arm_const as ac, mips_const as mc, m68k_const as kc, ppc_const as pc_
LIMIT = 200
f = open(sys.argv[1], "rb").read()
c64, be = f[4] == 2, f[5] == 2
E = ">" if be else "<"
mach = struct.unpack_from(E + "H", f, 18)[0]
entry, phoff = struct.unpack_from(E + ("QQ" if c64 else "II"), f, 24)
phnum = struct.unpack_from(E + "H", f, 56 if c64 else 44)[0]
# machine -> arch, mode, pc, sp, number, arguments, result, flag, the calls' numbers, open's flags
M = {8: (UC_ARCH_MIPS, (UC_MODE_MIPS64 if c64 else UC_MODE_MIPS32) | (UC_MODE_BIG_ENDIAN if be else 0), mc.UC_MIPS_REG_PC, 29 + mc.UC_MIPS_REG_0,
         2 + mc.UC_MIPS_REG_0, [4 + mc.UC_MIPS_REG_0 + i for i in range(4)], 7 + mc.UC_MIPS_REG_0,
         MIPS64 if c64 else MIPS, FLAGS_MIPS),
     243: (UC_ARCH_RISCV, UC_MODE_RISCV64 if c64 else UC_MODE_RISCV32, rv.UC_RISCV_REG_PC, rv.UC_RISCV_REG_X2, rv.UC_RISCV_REG_X17,
          [rv.UC_RISCV_REG_X10 + i for i in range(5)], "a0", NEW if c64 else NEW32, FLAGS),
     3: (UC_ARCH_X86, UC_MODE_32, xc.UC_X86_REG_EIP, xc.UC_X86_REG_ESP, xc.UC_X86_REG_EAX,
         [xc.UC_X86_REG_EBX, xc.UC_X86_REG_ECX, xc.UC_X86_REG_EDX, xc.UC_X86_REG_ESI], None, OLD, FLAGS),
     40: (UC_ARCH_ARM, UC_MODE_ARM, ac.UC_ARM_REG_PC, ac.UC_ARM_REG_R13, ac.UC_ARM_REG_R7,
          [ac.UC_ARM_REG_R0 + i for i in range(4)], "a0", OLD, FLAGS),
     22: (UC_ARCH_S390X, UC_MODE_BIG_ENDIAN, zc.UC_S390X_REG_PC, zc.UC_S390X_REG_R15, zc.UC_S390X_REG_R1,
          [zc.UC_S390X_REG_R2 + i for i in range(4)], "a0", OLD, FLAGS),
     2: (UC_ARCH_SPARC, UC_MODE_SPARC32 | UC_MODE_BIG_ENDIAN, sc.UC_SPARC_REG_PC, sc.UC_SPARC_REG_SP, sc.UC_SPARC_REG_G1,
         [sc.UC_SPARC_REG_O0, sc.UC_SPARC_REG_O1, sc.UC_SPARC_REG_O2, sc.UC_SPARC_REG_O3], "sparc",
         OLD_BRK17, FLAGS_SPARC),
     43: (UC_ARCH_SPARC, UC_MODE_SPARC64 | UC_MODE_BIG_ENDIAN, sc.UC_SPARC_REG_PC, sc.UC_SPARC_REG_SP, sc.UC_SPARC_REG_G1,
          [sc.UC_SPARC_REG_O0, sc.UC_SPARC_REG_O1, sc.UC_SPARC_REG_O2, sc.UC_SPARC_REG_O3], "sparc", OLD_BRK17, FLAGS_SPARC),
     20: (UC_ARCH_PPC, UC_MODE_PPC32 | UC_MODE_BIG_ENDIAN, pc_.UC_PPC_REG_PC, pc_.UC_PPC_REG_1, pc_.UC_PPC_REG_0,
         [pc_.UC_PPC_REG_0 + i for i in range(3, 7)], "cr", OLD, FLAGS),
     4: (UC_ARCH_M68K, UC_MODE_BIG_ENDIAN, kc.UC_M68K_REG_PC, kc.UC_M68K_REG_A7, kc.UC_M68K_REG_D0,
         [kc.UC_M68K_REG_D1 + i for i in range(4)], None, OLD, FLAGS)}
arch, mode, PC, SP, NR, ARGS, FLAG, NUMBERS, OPEN = M[mach]
u = Uc(arch, mode)
if mach == 4: u.ctl_set_cpu_model(kc.UC_CPU_M68K_M68040)
top = 0; PG = 0x1FFF if mach == 43 else 0xFFF  # SPARC64's pages are of 8 KiB
for i in range(phnum):
    b = phoff + i * (56 if c64 else 32)
    if c64: t, fl, off, va, pa, fs, ms = struct.unpack_from(E + "IIQQQQQ", f, b)
    else: t, off, va, pa, fs, ms, fl = struct.unpack_from(E + "IIIIIII", f, b)
    if t != 1: continue
    lo, hi = va & ~PG, (va + ms + PG) & ~PG
    u.mem_map(lo, hi - lo); u.mem_write(va, f[off:off + fs]); top = max(top, hi)
BRK0 = (top + 0xFFFFF) & ~0xFFFFF
u.mem_map(BRK0, 64 << 20)
S = 0x7F000000; u.mem_map(S, 1 << 20)
n = 8 if c64 else 4
sp = S + 0xE0000
u.mem_write(sp, start(E, n, sp, [b"prog"] + [a.encode() for a in sys.argv[2:]]))
u.reg_write(SP, sp - {2: 64, 43: 2175}.get(mach, 0))  # SPARC: below it, the room for a register window and the bias
if mach == 22: u.reg_write(zc.UC_S390X_REG_PSWM, 0x180000000 if c64 else 0x80000000)  # EA and BA, 64-bit addresses, or BA, 31
C = Calls(E, NUMBERS, OPEN, u.mem_read, u.mem_write, BRK0, BRK0 + (64 << 20))
status = None
def trap(uc, no, _):
    global status
    nr = uc.reg_read(NR); a = [uc.reg_read(r) for r in ARGS]
    try: r = C.call(nr, a)
    except Exit: status = C.status; uc.emu_stop(); return
    if r is None: print("uc: interrupt", no, "call", nr, "at", hex(uc.reg_read(PC)), file=sys.stderr); uc.emu_stop(); status = 254; return
    if FLAG == "cr":
        cr = uc.reg_read(pc_.UC_PPC_REG_CR) & ~0x10000000
        uc.reg_write(ARGS[0], abs(r)); uc.reg_write(pc_.UC_PPC_REG_CR, cr | (0x10000000 if r < 0 else 0)); return
    if FLAG == "a0":  # the result in the first argument's register, -errno
        uc.reg_write(ARGS[0], r & (2 ** (8 * n) - 1))
        if arch == UC_ARCH_RISCV:
            at = uc.reg_read(PC)
            if bytes(uc.mem_read(at, 4)) == b"\x73\0\0\0": uc.reg_write(PC, at + 4)
        if arch == UC_ARCH_S390X:
            at = uc.reg_read(PC)
            if bytes(uc.mem_read(at, 2)) == b"\x0a\0": uc.reg_write(PC, at + 2)
        return
    if FLAG == "sparc":  # Unicorn has no access to the carry: the ADDX after the trap is done here, not run
        uc.reg_write(ARGS[0], abs(r)); uc.reg_write(ARGS[1], int(r < 0)); at = uc.reg_read(PC)
        if bytes(uc.mem_read(at, 4)) in (b"\x91\xd0\x20\x10", b"\x91\xd0\x20\x6d"): at += 4
        uc.reg_write(PC, at + 4); return
    if FLAG is None: uc.reg_write(NR, r & (2 ** (8 * n) - 1))
    else: uc.reg_write(NR, abs(r)); uc.reg_write(FLAG, int(r < 0))
    if arch == UC_ARCH_MIPS: uc.reg_write(PC, uc.reg_read(PC))
    if arch == UC_ARCH_M68K:
        at = uc.reg_read(PC)  # it may still be on the trap
        if bytes(uc.mem_read(at, 2)) == b'\x4e\x40': uc.reg_write(PC, at + 2)
u.hook_add(UC_HOOK_INTR, trap)
t0 = time.time()
try: u.emu_start(entry, 0, timeout=LIMIT * 1000000)
except UcError as e: print("uc:", e, "at", hex(u.reg_read(PC)), file=sys.stderr); status = 255
print("status", status, "%.2f s" % (time.time() - t0), file=sys.stderr)
sys.exit(status if status is not None else 253)
