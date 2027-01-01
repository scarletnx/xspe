<!-- SPDX-License-Identifier: GPL-3.0-or-later -->

# Canadian crosses

## Index

* [The host's compiler](#the-hosts-compiler)
* [A folder for the host](#a-folder-for-the-host)
* [On the host](#on-the-host)
* [A compiler that runs on AArch64](#a-compiler-that-runs-on-aarch64)
* [Other hosts](#other-hosts)
* [Check each part](#check-each-part)

A Canadian cross has three machines:

| | What it does | In the example |
|---|---|---|
| **build** | makes the compiler | FreeBSD on x86-64 |
| **host** | runs the compiler | Linux on x86-64 |
| **target** | runs the compiler's programs | Linux on AArch64 |

GCC's manual uses the same three names ([Configure Terms and History](https://gcc.gnu.org/onlinedocs/gccint/Configure-Terms.html)). Here there is less to do than for GCC.
One `xcc` has every target, so the compiler that runs on the host is not made for a target. There are three parts:

1. `ctil`, a program of the build machine, writes the C of `xcc` and `cbcaot`.
2. A cross-compiler from build to host compiles that C. The results run on the host.
3. A cross-compiler from build to target compiles the target's runtime, once. For AArch64 it is freestanding.

First make the compiler of the build machine ([cross-compiler.md](cross-compiler.md#build-it)). Its `ctil` is used
again, and it is good to know that the compiler works before you move it.

All of the example was run, but for what is marked.

## The host's compiler

`linux.cmake` is the toolchain file of [cross-compiling.md](cross-compiling.md#a-toolchain-file): clang for Linux on
x86-64, with Linux's headers and libraries as the sysroot.

```sh
cmake -S . -B canadian -G Ninja -DCMAKE_BUILD_TYPE=Release \
    -DCMAKE_TOOLCHAIN_FILE=$PWD/linux.cmake \
    -DXSPE_HOST_CTIL=$PWD/build/tools/ctil/ctil \
    -DXSPE_MACHINE=cbc -DXSPE_BUILD_XCC=ON -DXSPE_ENABLE_TESTING=OFF \
    "-DXSPE_XCC_A64_CC=clang --target=aarch64-linux-gnu -fuse-ld=lld"
cmake --build canadian --target xcc cbcaot cbcaot_exe                 # 87 s: the host's programs
cmake --build canadian --target cbcaot_a64 cbcaot_a64_runtime         # 27 s: the target's translator and runtime
```

* `CMAKE_TOOLCHAIN_FILE` says the host, `XSPE_XCC_A64_CC` the target.
* `XSPE_BUILD_XCC=ON` is necessary: a cross build leaves xcc out by default.
* `cbcaot_exe` is the runtime for programs of the host itself.
* FreeBSD's own clang does not do for the host, because it has no compiler headers (`stddef.h`). A clang from ports or
  packages does.

## A folder for the host

Link `xcc` again with no build paths, and put the parts beside it. Its objects are the ones of the host's compiler, and xcc
links its own objects alone, so the host's compiler links them (#6851):

```sh
mkdir -p stage/libc
clang --target=x86_64-redhat-linux --sysroot=/compat/linux -fuse-ld=lld -std=c99 -O2 \
    -DCTIL_PREFIX=xcc '-DCTIL_ENV_PREFIX="XCC_"' -Itools/ctil/resolute/common -o stage/xcc \
    tools/xcc/xcc_paths.c $(find canadian -path '*xcc_objs.dir*' -name '*.o') -lm -lpthread
cp $(find canadian/tools/cbcaot -maxdepth 1 -type f \( -name cbcaot -o -name cbcaot_exe \
    -o -name cbcaot_a64 -o -name cbcaot_exe_a64 \)) stage/
cp tools/xcc/libc/*.c stage/libc/
```

## On the host

```sh
stage/xcc -o hello hello.c                                            # a program of the host
stage/xcc -t aarch64-aapcs --os=linux -o hello-arm64 hello.c          # a program of the target
```

C, C++ and Rust programs were made for both. The host was FreeBSD's Linux emulation, and the arm64 programs ran on
Alpine Linux in `qemu-system-aarch64`. What each language can do is the same as in
[cross-compiler.md](cross-compiler.md#languages).

## A compiler that runs on AArch64

`xcc_a64_dist` makes a whole folder for an AArch64 host, from the first build tree and with no toolchain file. Here
`XSPE_XCC_A64_CC` must link normal programs, so it needs an arm64 sysroot with a C library:

```sh
cmake -S . -B build "-DXSPE_XCC_A64_CC=$PWD/a64-cc"
cmake --build build --target xcc_a64_dist                             # run: 284 s; build/xcc-a64
```

`a64-cc` was this script. The sysroot is the unpacked `musl-dev` and `linux-headers` packages of Alpine for `aarch64`,
and `rd` a clang resource folder: clang's own `include`, and Alpine's `compiler-rt` libraries.

```sh
#!/bin/sh
exec clang --target=aarch64-alpine-linux-musl --sysroot=/path/sys -resource-dir=/path/rd \
    -rtlib=compiler-rt -unwindlib=none -fuse-ld=lld -Wno-unused-command-line-argument "$@"
```

A GCC for `aarch64-linux-gnu` with its libraries, or the NDK's `aarch64-linux-android30-clang`, also does (not run).

On the arm64 Linux machine, `xcc -o hello hello.c` made programs in the three languages, and they ran. xcc reserves a
large address range: with 2 GB of memory it stopped with `mmap of guest memory: Out of memory`. With 4 GB and
`sysctl vm.overcommit_memory=1` it worked.

## Other hosts

| Host | How | Here |
|---|---|---|
| Linux on another CPU | a toolchain file as above. `tools/dist/dist.sh -t linux-riscv64` and others do it on Linux with `<triple>-gcc`. On a CPU other than x86-64 and AArch64, xcc makes programs for these two and none for its own host | not run |
| Windows | `XSPE_XCC_WIN64_CC` with `xcc_win64_dist`; `XSPE_XCC_WINARM64_CC` with `xcc_winarm64_dist` | not run: no MinGW |
| MS-DOS | `dist.sh -t dos-i486` (DJGPP) makes `XCC.EXE`, with no `cbcaot`: it writes bitcode | not run |
| macOS, iOS | on a Mac alone (`dist.sh`) | not run |
| Android | `XSPE_XCC_A64_CC` of the NDK, `dist.sh -t android-arm64` | not run |

## Check each part

A mistake in one of the three machines shows late, so look at the files:

```sh
file stage/xcc stage/cbcaot stage/cbcaot_a64      # the host's: x86-64, Linux
file stage/cbcaot_exe                             # the host's
file stage/cbcaot_exe_a64                         # the target's: aarch64
file hello-arm64                                  # the target's
```

`Exec format error` during the build means that a program of the host ran on the build machine: `XSPE_HOST_CTIL` or
`XSPE_BUILD_CC` names the wrong one.
