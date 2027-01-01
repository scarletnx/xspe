<!-- SPDX-License-Identifier: GPL-3.0-or-later -->

# Making a cross-compiler for C, C++ and Rust

## Index

* [What works](#what-works)
  * [Targets](#targets)
  * [Languages](#languages)
* [Build it](#build-it)
* [Add the AArch64 runtime](#add-the-aarch64-runtime)
* [No runtime at all: `--standalone`](#no-runtime-at-all---standalone)
* [Windows](#windows)
* [Take it out of the build tree](#take-it-out-of-the-build-tree)
* [When it does not work](#when-it-does-not-work)

This tree has its own compiler. `tools/xcc` reads C, C++ and Rust and writes the C bitcode (`src/isa/cbc`).
`tools/cbcaot` translates the bitcode to machine code and writes the executable. There is no assembler, no linker and
no system C library in between: the C library is `tools/xcc/libc`, compiled into each program.

So there is not one compiler for each target. One `xcc` knows every target, and `-t` names it. What a target needs
besides `xcc` is a `cbcaot` that writes its instructions and a **runtime** for it, a file that cbcaot copies into each
program.

To use the compiler, read [cross-compiling.md](cross-compiling.md). To build it here for another machine, read
[canadian-cross.md](canadian-cross.md). The compiler's own page is [tools/xcc/README.md](../../tools/xcc/README.md).

Commands marked **run** were run on FreeBSD 15 on x86-64 with this tree. Their arm64 results ran on Alpine Linux for
AArch64 in `qemu-system-aarch64`, and their x86-64 Linux results under FreeBSD's Linux emulation. The others are
marked **not run**.

## What works

### Targets

`xcc --targets` lists 241. They differ in how far they go:

| Target (`-t`) | Bitcode | Object | Executable |
|---|---|---|---|
| `x86_64-sysv` | yes | yes | yes. For the system that made the runtime, or for Linux with `--standalone` (run) |
| `aarch64-aapcs` (Linux) | yes | yes | yes, with the AArch64 runtime or with `--standalone` (run) |
| `x86_64-darwin`, `aarch64-darwin` | yes | yes | a Mach-O file is written (run); no Mac ran it here |
| `x86_64-win64`, `aarch64-win64` | yes | not tried | yes with the Windows runtime, which needs llvm-mingw or MinGW (not run). Without it: `the runtime is not a Windows PE executable` |
| `riscv64-lp64d` | yes | yes: `cbcaot_rv64` writes an ELF object (run) | yes, a static one for Linux ([executables.md](executables.md)) |
| MIPS | yes | yes for `mipsel-o32`, of a program without atomics: its CPU is the R3000A, and MIPS I has no `ll` and `sc` ([MIPSIV]), so `cbcaot_mips` refuses them, and the C library with them, by name (run) | `mipsel-o32`: yes, atomics too, a static one of one thread for Linux ([executables.md](executables.md)) |
| the other little-endian ones (`i386-sysv`, `arm-aapcs`, ...) | yes, C (run for these two) | no `cbcaot` | those in the matrix of [executables.md](executables.md): `i386-sysv` (`xcc -m32`), `arm-aapcs`, `loongarch64-lp64d`, ... |
| the big-endian ones (`m68k-sysv`, `ppc64-elfv2`, ...) | C alone | no | those in the matrix: `m68k-sysv`, `ppc32-sysv`, `sparc-sysv`, ... |
| `cdc60-cabi` and others whose `char` is not 8 bits | refused | no | no |

`xcc -t TARGET -o OUT FILE.c` is the link for all of them. Where a target has no executable, `cbcaot_mop` says why.

The bitcode is a program too: the `cbc` machine runs it (`-DXSPE_MACHINE=cbc`; [run.md](../run.md#the-c-bitcode)).

### Languages

| | C | C++ | Rust |
|---|---|---|---|
| Files | `.c` | `.cpp` `.cc` `.cxx` `.C` `.ii` | `.rs`, one file, the crate |
| Library | `tools/xcc/libc`: stdio, malloc, math, threads, sockets, POSIX files | none: no `<vector>`, no `<iostream>`, nothing of `std` | none: no `std`, and no call into `core` |
| Works | C99 and much of C11, C23 and GNU C | classes, virtual functions, templates, concepts, lambdas, `constexpr` | functions, structs, enums, `match`, references, arrays, `extern` functions of C; the borrow checker runs first |
| Refused | inline assembly, `__int128` values | `new`, `delete` and `throw` (`new without host mode`), `dynamic_cast`, coroutines, modules, calls of variadic C functions (`printf`) | macros (so no `println!` and no `panic!`), `for`, generics and trait methods in what is compiled, floats, slices and `str`, closures, `Drop`, more than 8 parameters |
| `-c` | an object that only xcc links (the preprocessed text) | a real ELF object, which the system's `cc` links and xcc does not | refused: `a .rs file goes with the link or --exe` |

* Every refusal names its place and reason, as `hello.cpp:8:5: not lowered: ...`. The full lists are in
  [the C++ page](../../tools/xcc/cxx/README.md) and [the Rust page](../../tools/xcc/rust/README.md).
* C++ reaches C's library through functions of C linkage with fixed parameters. For `printf`, write a C function that
  calls it and link the two files.
* Rust is edition 2024: `unsafe extern "C" { fn putchar(c: i32) -> i32; }`.
* One link takes C with C++, or C with Rust. C++ and Rust together are refused.

The code is slower than that of an optimising compiler: about 8 times slower than `clang -O2`
([todo/tools.md](../todo/tools.md#xcc)).

## Build it

It needs CMake, Ninja, Python 3 and a C compiler. The machine `cbc` is the smallest build that has all of it.

```sh
cmake -S . -B build -G Ninja -DCMAKE_BUILD_TYPE=Release \
    -DXSPE_MACHINE=cbc -DXSPE_BUILD_XCC=ON -DXSPE_ENABLE_TESTING=OFF
cmake --build build --target xcc cbcaot cbcaot_exe cbcaot_a64          # run: 260 s with 4 jobs
```

| Target | What it makes |
|---|---|
| `xcc` | `build/tools/xcc/xcc` |
| `cbcaot`, `cbcaot_exe` | the translator for x86-64, and the runtime for programs of the building system |
| `cbcaot_a64` | the translator for AArch64 |
| `cbcaot_rv64`, `cbcaot_mips` | translators to objects for RISC-V 64 and MIPS |

Try it on the building machine first:

```sh
printf '#include <stdio.h>\nint main(void) { printf("hello\\n"); return 0; }\n' > hello.c
build/tools/xcc/xcc -o hello hello.c && ./hello       # run
```

A program has the C standard's headers and functions alone. One that uses `<unistd.h>` or `gettimeofday` takes those of
its target's system with `--syslib` (tools/xcc/README.md, "The C library and the system").

This `xcc` knows where the rest is in the build tree, so it works from every folder while the build tree stays.

## Add the AArch64 runtime

The runtime is C, so another compiler makes it once. It is freestanding: clang needs no sysroot and no arm64 C
library.

```sh
cmake -S . -B build "-DXSPE_XCC_A64_CC=clang --target=aarch64-linux-gnu -fuse-ld=lld"
cmake --build build --target cbcaot_a64_runtime       # run: 3 s
build/tools/xcc/xcc -t aarch64-aapcs --os=linux -o hello-arm64 hello.c
```

A GCC cross-compiler (`aarch64-linux-gnu-gcc`) also does for `XSPE_XCC_A64_CC` (not run). Without this step the link
ends with `the runtime .../cbcaot_exe_a64 does not open`.

## No runtime at all: `--standalone`

```sh
build/tools/xcc/xcc --standalone -o hello-linux hello.c                                # run
build/tools/xcc/xcc --standalone -t aarch64-aapcs --os=linux -o hello-arm64 hello.c    # run
```

It writes a static Linux ELF file with Linux's system calls in it, whatever the building system is. Nothing else is
necessary, so it is the shortest way to an arm64 Linux program. It has limits that the link does **not** tell you:

* **A virtual call in C++ fails at run time**, with status 1 or 2 and no message. The runtime has an interpreter for a
  block that was not translated, and a standalone program has none. C++ without virtual functions works.
* **`pthread_create` gives an error.** The same program works with the runtime.

Use the runtime for these programs.

## Windows

Not run: this server has no MinGW. The options are in `tools/cbcaot/CMakeLists.txt`:

```sh
cmake -S . -B build -DXSPE_XCC_WIN64_CC=x86_64-w64-mingw32-clang            # and XSPE_XCC_WINARM64_CC
cmake --build build --target xcc_win64_dist                                 # xcc_winarm64_dist
build/tools/xcc/xcc -t x86_64-win64 -o hello.exe hello.c
```

The `_dist` target also makes a compiler that runs on Windows.

## Take it out of the build tree

`xcc` has the build tree's paths in it, from `tools/xcc/xcc_paths.c`. Two ways to move it:

* Name the parts at each call: `--cbcaot PATH`, `--cbcaot-a64 PATH` and `--libc-dir DIR`.
* Link `xcc` again with no paths. It then takes what is beside it. The objects are the ones of the build's C compiler, and
  xcc links its own objects alone, so that compiler links them (#6851):

```sh
mkdir -p stage/libc
cc -std=c99 -O2 -DCTIL_PREFIX=xcc '-DCTIL_ENV_PREFIX="XCC_"' -Itools/ctil/resolute/common -o stage/xcc \
    tools/xcc/xcc_paths.c $(find build -path '*xcc_objs.dir*' -name '*.o') -lm -lpthread
cp $(find build/tools/cbcaot -maxdepth 1 -type f \( -name cbcaot -o -name cbcaot_exe \
    -o -name cbcaot_a64 -o -name cbcaot_exe_a64 \)) stage/
cp tools/xcc/libc/*.c stage/libc/
```

The folder `stage` can go anywhere on a machine of the same kind. This was run for a compiler for Linux
([canadian-cross.md](canadian-cross.md)); the build tree was moved away for the test.

`tools/dist/dist.sh -t TARGET` makes the released archive (`xcc`, its parts and the GUI). It builds Linux archives on
Linux alone, and Windows and MS-DOS ones on Linux x86-64 or with `LLVM_MINGW` or `DJGPP` set. Elsewhere it stops with
status 3 (seen on FreeBSD). No archive was made for this page.

## When it does not work

| Message | Cause |
|---|---|
| `the runtime ... does not open` | [Add the AArch64 runtime](#add-the-aarch64-runtime) |
| `cbcaot_mop: no executables for ...`, `no machine of tools/cbcaot/machs.lisp is for ...` | the target has no executable yet ([executables.md](executables.md)): `--bitcode` or an object |
| `it is not of the C standard, and --syslib gives ...` | the program uses more than C's own library: `--syslib` |
| `an object that xcc -c did not write` | xcc links its own C objects alone: give it the source |
| `not lowered: a big-endian target for a C++ or Rust file` | C alone goes there, to bitcode |
| `not lowered: a function of C linkage that no file of the link defines` | give the C file that has it |
| `mmap of guest memory: Out of memory` | xcc reserves a large address range. On Linux with 2 GB it needed `vm.overcommit_memory=1` (seen with 4 GB) |
