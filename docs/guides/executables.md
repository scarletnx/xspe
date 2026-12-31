# Executables for every ISA

Which ISAs `cbcaot` writes an executable for, and how each was checked. x86-64 and AArch64 have recompilers of their
own (`cbcaot`, `cbcaot_a64`). Every other machine goes through `cbcaot_mop` (`tools/cbcaot/mopaot.lisp`): one
translator and one ELF writer, which read a table of machine operations for each ISA.

* The table is not written by hand. `src/rec/mopsolv.lisp` runs the ISA's own instructions on its step function and
  keeps the encodings that do one of the operations; `src/rec/mopcomp.lisp` puts missing ones together from others.
  The tables are in `tools/cbcaot/mops/`.
* What is not in an instruction (ELF numbers, the system call) is in `tools/cbcaot/machs.lisp`.
* Floating point, atomics and system calls are C (`tools/xcc/libc/soft/cbcrt.c`), compiled into the image.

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
| `arm` | 32-bit, 40 | little | passes in Unicorn |
| `hppa32` | 32-bit, PA-RISC 1.1, 15 | big | passes in QEMU (`qemu-system-hppa`, no kernel) |
| `s390x` | 64-bit, 22 | big | passes in Unicorn |
| `sparc32` | 32-bit, 2 | big | passes in Unicorn; the runner itself does the `addx` after a trap, since Unicorn gives no access to the carry |
| `sparc64` | 64-bit, 43 | big | passes in Unicorn, with the same help |
| `nios2` | 32-bit, 113 | little | passes `all.c` on xspe's own step function (`own.lisp`): QEMU no longer has it |
| `microblazeel` | 32-bit, 189 | little | passes in `qemu-system-microblaze -M none` |
| `lm32` | 32-bit, 138 | big | passes `all.c` on xspe's own step function |
| `hexagon` | 32-bit, 164 | little | passes in `qemu-system-hexagon -M virt` |
| `iq2000` | 32-bit, 0xFEBA | big | passes `all.c` on xspe's own step function |
| `m32r` | 32-bit, 88 | big | passes `all.c` on xspe's own step function |
| `csky` | 32-bit, 252 | little | passes `all.c` on xspe's own step function |
| `arc` | 32-bit, 93 | little | passes `all.c` on xspe's own step function |
| `rx` | 32-bit, 173 | little | passes `all.c` on xspe's own step function |
| `fr` | 32-bit, 84 | big | passes `all.c` on xspe's own step function |
| `cris` | 32-bit, 76 | little | passes `all.c` on xspe's own step function |
| `ft32` | 32-bit, 222 | little | passes `all.c` on xspe's own step function |
| `v810` | 32-bit, 36 | little | passes `all.c` on xspe's own step function |
| `mep` | 32-bit, 0xF00D | big | passes `all.c` on xspe's own step function |
| `frv` | 32-bit, 0x5441 | big | passes `all.c` on xspe's own step function |
| `nds32` | 32-bit, 167 | little | passes `all.c` on xspe's own step function |
| `crx` | 32-bit, 114 | little | passes `all.c` on xspe's own step function |
| `score` | 32-bit, 135 | big | passes `all.c` on xspe's own step function |
| `mn10300` | 32-bit, 89 | little | passes `all.c` on xspe's own step function |
| `i386` | 32-bit, 3 | little | passes in Unicorn |
| `amd29k` | 32-bit, 0 | big | passes `all.c` on xspe's own step function |
| `ns32k` | 32-bit, 97 | little | passes `all.c` on xspe's own step function |
| `la32` | 32-bit, 258 | little | passes `all.c` on xspe's own step function |
| `bfin` | 32-bit, 106 | little | passes `all.c` on xspe's own step function |
| `ppc64` | 64-bit, 21 | big | passes in `qemu-system-ppc64 -M none` |
| `xtensa` | 32-bit, 94 | little | passes in `qemu-system-xtensa -M none` |
| `vax` | 32-bit, 75 | little | passes `all.c` on xspe's own step function |
| `h8300` | 32-bit, 47 | big | passes `all.c` on xspe's own step function |
| `epiphany` | 32-bit, 0x1223 | little | passes `all.c` on xspe's own step function |
| `tilegx` | 64-bit, 191 | little | passes `all.c` on xspe's own step function |
| `videocore` | 32-bit, 137 | little | passes `all.c` on xspe's own step function |
| `clipper` | 32-bit, 127 | little | passes `all.c` on xspe's own step function |
| `tricore` | 32-bit, 44 | little | passes `all.c` on xspe's own step function |
| `c6x` | 32-bit, 140 | little | passes `all.c` on xspe's own step function |
| `cy180` | 64-bit, 0 | big | passes `all.c` on xspe's own step function; its `short` is of 32 bits, so the C library, which needs `int16_t`, is not built |

The runners serve the system calls themselves: no Linux kernel of these machines has run the files. A machine that
passes on xspe's own step function alone was found and run by the same description of its ISA: an error in that
description would not show.

A machine without a system has its output in memory at the symbol `__cbcrt_console` (its length at `__cbcrt_console_n`)
and its status at `__cbcrt_status`, all ones until the program ends. It is linked at 0x10000, all of it to be loaded.

## Use

    xcc -t sparc-sysv -o hello hello.c

`xcc` adds its C library and `tools/xcc/libc/soft/cbcrt.c` and runs `cbcaot_mop --target=sparc-sysv`. The names of
`xcc`'s targets for each machine are in `tools/cbcaot/machs.lisp` (`:targets`). For every machine that
passes in Unicorn or QEMU, a program with `printf` of doubles, `qsort`, `malloc`, `strtod` and `sin` (`prog.c`) was linked
this way and gave the output and the status of the same program built by the host's compiler. On xspe's own step function
that program takes too long, and `all.c` alone was run.

Limits:

* No threads, sockets or signals: those system calls give `ENOSYS`.
* The program is linked for addresses below 2 GiB.

## Tests

The runners in `tests/xcc/mop` stand in for a kernel: they lay out the start's stack as Linux does and serve the system
calls, with files in memory.

    ctest -R mop_run_      # two programs for each machine, linked, and run where Unicorn's Python module or QEMU is
    ctest -R mop_table_    # each entry of each table, on the ISA's own step function
    ninja mop_solve_m68k   # the search again, into tools/cbcaot/mops/m68k.lisp

A file of `tools/cbcaot/solve` is all that is written by hand for a table: the ISA's step function and the registers.
