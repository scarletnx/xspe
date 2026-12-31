# SPDX-License-Identifier: GPL-3.0-or-later
# calls.py: the Linux system calls that uc.py and qr.py serve, by each machine's own numbers (QEMU's linux-user/<arch>:
# syscall.tbl, target_fcntl.h, init_main_thread). Files are in memory: nothing of the host is opened.
import struct, sys
OLD = {1: "exit", 3: "read", 4: "write", 5: "open", 6: "close", 10: "unlink", 19: "lseek", 20: "getpid", 45: "brk"}
NEW = {93: "exit", 63: "read", 64: "write", 56: "openat", 57: "close", 35: "unlinkat", 62: "lseek", 172: "getpid", 214: "brk"}
NEW32 = {**NEW, 62: "llseek"}
OLD_BRK17 = {17 if k == 45 else k: v for k, v in OLD.items()}
MIPS = {4000 + k: v for k, v in OLD.items()}
MIPS64 = {5058: "exit", 5000: "read", 5001: "write", 5002: "open", 5003: "close", 5085: "unlink", 5008: "lseek", 5038: "getpid",
          5012: "brk"}
ALPHA = {45 if k == 5 else k: v for k, v in OLD_BRK17.items()}
XTENSA = {118: "exit", 12: "read", 13: "write", 8: "open", 9: "close", 38: "unlink", 15: "lseek", 120: "getpid", 83: "brk"}
# O_CREAT, O_EXCL, O_TRUNC, O_APPEND
FLAGS, FLAGS_MIPS, FLAGS_SPARC = (0o100, 0o200, 0o1000, 0o2000), (0x100, 0x400, 0x200, 8), (0x200, 0x800, 0x400, 8)

class Exit(Exception): pass

class Calls:
    def __init__(self, E, numbers, flags, read, write, brk, brk_end):
        self.E = E
        self.numbers, self.flags, self.mem_read, self.mem_write = numbers, flags, read, write
        self.brk0, self.top, self.brk_end = brk, brk, brk_end
        self.files, self.fds = {}, {}
    def name(self, a):
        s = b""
        while not s.endswith(b"\0"): s += self.mem_read(a + len(s), 1)
        return s[:-1]
    def call(self, nr, a):
        """the result (-errno where it failed), or None for a number that is not served"""
        k = self.numbers.get(nr)
        if k == "openat": return self.open(*a[1:4])
        if k == "unlinkat": return -2 if self.files.pop(self.name(a[1]), None) is None else 0
        return getattr(self, k)(*a) if k else None
    def exit(self, s, *_): self.status = s & 255; raise Exit
    def getpid(self, *_): return 1
    def unlink(self, p, *_): return -2 if self.files.pop(self.name(p), None) is None else 0
    def open(self, p, f, mode, *_):
        creat, excl, trunc, append = self.flags
        if f & ~(3 | creat | excl | trunc | append): return -22
        n = self.name(p)
        if n not in self.files:
            if not f & creat: return -2
            self.files[n] = bytearray()
        elif f & creat and f & excl: return -17
        if f & trunc: del self.files[n][:]
        fd = 3 + len(self.fds); self.fds[fd] = [self.files[n], 0, f & append]
        return fd
    def close(self, fd, *_): return 0 if self.fds.get(fd) and self.fds.update({fd: None}) is None else -9
    def read(self, fd, p, n, *_):
        if fd == 0: return 0
        o = self.fds.get(fd)
        if not o: return -9
        d = bytes(o[0][o[1]:o[1] + n]); self.mem_write(p, d) if d else None; o[1] += len(d)
        return len(d)
    def write(self, fd, p, n, *_):
        d = bytes(self.mem_read(p, n)) if n else b""
        if fd in (1, 2):
            f = sys.stderr if fd == 2 else sys.stdout; f.buffer.write(d); f.flush()
            return n
        o = self.fds.get(fd)
        if not o: return -9
        if o[2]: o[1] = len(o[0])
        o[0][o[1]:o[1] + n] = d; o[1] += n
        return n
    def llseek(self, fd, hi, lo, p, whence, *_):
        r = self.lseek(fd, hi << 32 | lo, whence)
        if r >= 0: self.mem_write(p, struct.pack(self.E + "Q", r)); r = 0
        return r
    def lseek(self, fd, off, whence, *_):
        o = self.fds.get(fd)
        if not o: return -29
        if off >> 31 & 1: off -= 1 << (64 if off >> 32 else 32)
        o[1] = off + (0, o[1], len(o[0]))[whence]
        return o[1]
    def brk(self, to, *_):
        if self.brk0 <= to < self.brk_end: self.top = to
        return self.top

def start(E, word, argc_at, strings):
    """the start's data for a stack at ARGC_AT: argc, argv, no environment, no auxiliary vector, the STRINGS after them"""
    P = "Q" if word == 8 else "I"; at = argc_at + word * (len(strings) + 5); ptrs = []; tail = b""
    for s in strings: ptrs.append(at + len(tail)); tail += s + b"\0"
    return struct.pack(E + P * (len(strings) + 5), len(strings), *ptrs, 0, 0, 0, 0) + tail
