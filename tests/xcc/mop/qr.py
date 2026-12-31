#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
# qr.py NAME ELF: run a static executable of tools/cbcaot/machs.lisp in qemu-system-X -M none, over GDB's remote
# protocol: a breakpoint on each system call instruction, the calls served here; ends with the program's status
import sys, struct, socket, subprocess, time, os
from calls import *
# name -> qemu, cpu, trap bytes, gdb numbers of pc, sp, number, arguments, result, flag, the calls' numbers, open's flags
Q = {"sh4": ("sh4", "sh7751r", bytes([0x13, 0xC3]), 16, 15, 3, [4, 5, 6, 7], 0, None, OLD, FLAGS),
     "or1k": ("or1k", "any", bytes([0x20, 0, 0, 1]), 33, 1, 11, [3, 4, 5, 6, 7], 11, None, NEW32, FLAGS),
     "alpha": ("alpha", "ev67", bytes([0x83, 0, 0, 0]), 64, 30, 0, [16, 17, 18, 19], 0, 19, ALPHA, FLAGS_SPARC),
     "microblaze": ("microblaze", "any", bytes([0xB9, 0xCC, 0, 8]), 32, 1, 12, [5, 6, 7, 8], 3, None, OLD, FLAGS),
     "microblazeel": ("microblaze", "any,little-endian=on", bytes([8, 0, 0xCC, 0xB9]), 32, 1, 12, [5, 6, 7, 8], 3, None, OLD, FLAGS),
     "hppa32": ("hppa", "pa-7300lc", bytes([0xE4, 0, 0x82, 0, 8, 0, 2, 0x40]), 33, 30, 20, [26, 25, 24, 23], 28, None, OLD, FLAGS_MIPS),
     "hexagon": ("hexagon", "v73", bytes([4, 0xC0, 0, 0x54]), 41, 29, 6, [0, 1, 2, 3, 4], 0, None, NEW32, FLAGS),
     "xtensa": ("xtensa", "lx106", bytes([0, 0x50, 0]), 16, 1, 2, [6, 3, 4, 5], 2, None, XTENSA, FLAGS),
     "ppc64": ("ppc64", "970", bytes([0x44, 0, 0, 2]), 64, 1, 0, [3, 4, 5, 6], 3, "cr", OLD, FLAGS),
     "la64": ("loongarch64", "la464", bytes([0, 0, 0x2B, 0]), 33, 3, 11, [4, 5, 6, 7], 4, None, NEW, FLAGS)}
qemu, cpu, trap, PC, SP, NR, ARGS, RES, FLAG, NUMBERS, OPEN = Q[sys.argv[1]]
f = open(sys.argv[2], "rb").read(); c64, be = f[4] == 2, f[5] == 2; E = ">" if be else "<"; O = "big" if be or qemu == "microblaze" else "little"  # QEMU gives the registers in its own order
entry, phoff = struct.unpack_from(E + ("QQ" if c64 else "II"), f, 24)
n = 8 if c64 else 4; segs = []; top = 0; site = None
for i in range(struct.unpack_from(E + "H", f, 56 if c64 else 44)[0]):
    b = phoff + i * (56 if c64 else 32)
    if c64: t, fl, off, va, pa, fs, ms = struct.unpack_from(E + "IIQQQQQ", f, b)
    else: t, off, va, pa, fs, ms, fl = struct.unpack_from(E + "IIIIIII", f, b)
    segs.append((va, f[off:off + fs])); top = max(top, va + ms)
    if fl & 1:
        d = f[off:off + fs]; k = d.find(trap); hits = []
        while k >= 0: hits.append(va + k); k = d.find(trap, k + 1)
port = 20000 + os.getpid() % 20000
p = subprocess.Popen(["qemu-system-" + qemu, "-M", "virt" if qemu == "hexagon" else "none",  # its CPU wants a board's TLB
                      "-cpu", cpu, "-m", "256M", "-S", "-display", "none", "-monitor", "none",
                      "-serial", "none", "-gdb", "tcp:127.0.0.1:%d" % port]
                     # -M none resets no CPU, and Xtensa's region protection is set by the reset: the loader does one
                     + (["-device", "loader,addr=%d,cpu-num=0" % entry] if qemu == "xtensa" else []), stderr=subprocess.PIPE)
status = None
try:
    for _ in range(100):
        try: s = socket.create_connection(("127.0.0.1", port), 90); break
        except OSError: time.sleep(0.1)
    s.setsockopt(socket.IPPROTO_TCP, socket.TCP_NODELAY, 1); buf = b""
    def cmd(x):
        global buf
        s.sendall(b"$" + x + b"#%02x" % (sum(x) & 255))
        while True:
            while b"#" not in buf or len(buf) < buf.index(b"#") + 3:
                d = s.recv(65536)
                if not d: raise EOFError("qemu went")
                buf += d
            i, j = buf.index(b"$"), buf.index(b"#"); r = buf[i + 1:j]; buf = buf[j + 3:]; s.sendall(b"+")
            return r
    cmd(b"qSupported:xmlRegisters=i386"); cmd(b"?")
    def put(a, d):
        for i in range(0, len(d), 1024):
            r = cmd(b"M%x,%x:" % (a + i, len(d[i:i + 1024])) + d[i:i + 1024].hex().encode()); assert r == b"OK", (hex(a + i), r)
    get = lambda a, k: bytes.fromhex(cmd(b"m%x,%x" % (a, k)).decode())
    rr = lambda k: int.from_bytes(bytes.fromhex(cmd(b"p%x" % k).decode()), O)
    def wr(k, v):
        size = len(cmd(b"p%x" % k)) // 2; r = cmd(b"P%x=" % k + (v & (1 << 8 * size) - 1).to_bytes(size, O).hex().encode()); assert r == b"OK", (k, r)
    if sys.argv[1] == "alpha":  # QEMU walks a 3-level page table (8 KiB pages) at PTBR, 0 after reset: the first 256 MiB
        cmd(b"Qqemu.PhyMemMode:1"); pte = lambda pfn: struct.pack("<Q", pfn << 32 | 0xFF01)
        put(0, pte(0x7F00)); put(0x7F00 << 13, b"".join(pte(0x7E00 + i) for i in range(32)))
        for i in range(32): put((0x7E00 + i) << 13, b"".join(pte(i * 1024 + k) for k in range(1024)))
    def go(a):
        wr(PC, a)
        if qemu == "hppa": wr(35, a + 4)  # the instruction address queue's second entry
    if qemu == "ppc64": wr(65, 1 << 63 | 1 << 60)  # the MSR: SF, 64-bit addresses, and HV, real addresses that are memory's
    for a, d in segs: put(a, d)
    S = 0x0F000000; put(S, start(E, n, S, [b"prog"] + [a.encode() for a in sys.argv[3:]]))
    C = Calls(E, NUMBERS, OPEN, get, put, (top + 0xFFFFF) & ~0xFFFFF, S - 65536)
    for h in hits: cmd(b"Z0,%x,4" % h)
    if qemu == "hppa": wr(0, 8)  # the PSW: QEMU makes its address mask here, and -M none has no reset that does
    if qemu == "hppa": wr(24, S + 4); wr(25, 1); wr(SP, S + 4096)  # the stack grows up, argv is in r24
    else: wr(SP, S)
    go(entry); t0 = time.time()
    while status is None:
        r = cmd(b"c"); pc = rr(PC)
        if pc not in hits: print("qr: stopped", r[:20], "at", hex(pc), file=sys.stderr); status = 255; break
        nr = rr(NR)
        try: v = C.call(nr, [rr(k) for k in ARGS])
        except Exit: status = C.status; break
        if v is None: print("qr: call", nr, file=sys.stderr); status = 254; break
        if FLAG == "cr": wr(66, rr(66) & ~0x10000000 | (0x10000000 if v < 0 else 0)); v = abs(v)  # CR0's SO
        elif FLAG is not None: wr(FLAG, int(v < 0)); v = abs(v)
        wr(RES, v); go(pc + len(trap))
    print("status", status, "%.2f s" % (time.time() - t0), file=sys.stderr)
finally:
    p.kill()
sys.exit(status if status is not None else 253)
