# Executables for every ISA

Which ISAs `cbcaot` writes an executable for, and how each was checked. x86-64 and AArch64 have recompilers of their
own (`cbcaot`, `cbcaot_a64`). Every other machine goes through `cbcaot_mop` (`tools/cbcaot/mopaot.lisp`): one
translator and one ELF writer, which read a table of machine operations for each ISA.

* The table is not written by hand. `src/rec/mopsolv.lisp` runs the ISA's own instructions on its step function and
  keeps the encodings that do one of the operations; `src/rec/mopcomp.lisp` puts missing ones together from others.
  The tables are in `tools/cbcaot/mops/`.
* What is not in an instruction (ELF numbers, the system call) is in `tools/cbcaot/machs.lisp`.
* Floating point, atomics and system calls are C (`tools/cbcaot/cbcrt.c`), compiled into the image.

The program is slow: its registers are in memory, and a floating-point operation is a call.

## Matrix

"Passes" means that `tests/xcc/mop/all.c` ended with status 42: output, calls, recursion, function pointers, a switch,
globals, structures by value, 64-bit arithmetic and division, floating point, atomics.

| Machine | ELF | Byte order | State |
| --- | --- | --- | --- |
| `mipsel` | 32-bit, 8 | little | passes in Unicorn |
| `m68k` | 32-bit, 4 | big | passes in Unicorn (68040) |
| `sh4` | 32-bit, 42 | little | passes in `qemu-system-sh4 -M none` |
| `ppc32` | 32-bit, 20 | big | passes in Unicorn |
| `la64` | 64-bit, 258 | little | passes in `qemu-system-loongarch64 -M none` |
| `rv32` | 32-bit, 243 | little | passes in Unicorn |
| `rv64` | 64-bit, 243 | little | passes in Unicorn |
| `or1k` | 32-bit, 92 | big | passes in `qemu-system-or1k -M none` |
| `alpha` | 64-bit, 0x9026 | little | passes in `qemu-system-alpha -M none` (EV67), on page tables the runner writes |
| `microblaze` | 32-bit, 189 | big | passes in `qemu-system-microblaze -M none` |
| `arm` | 32-bit, 40 | little | declared, table not solved yet |
| `s390x` | 64-bit, 22 | big | declared, table not solved yet |
| `sparc32` | 32-bit, 2 | big | passes in Unicorn; the runner itself does the `addx` after a trap, since Unicorn gives no access to the carry |

The runners serve the system calls themselves: no Linux kernel of these machines has run the files.

The `xcc` driver does not use `cbcaot_mop` yet: `xcc -t TARGET -o OUT` still refuses these targets.
