<!-- SPDX-License-Identifier: GPL-3.0-or-later -->

# Cross-compiling

## Index

* [A program](#a-program)
  * [C](#c)
  * [C++](#c-1)
  * [Rust](#rust)
  * [Objects and bitcode for the other targets](#objects-and-bitcode-for-the-other-targets)
  * [With CMake](#with-cmake)
  * [Try the result](#try-the-result)
* [A kit for another host](#a-kit-for-another-host)
  * [A toolchain file](#a-toolchain-file)
  * [A platform](#a-platform)

Two things are cross-compiled here:

* [a program](#a-program), with the compiler that [cross-compiler.md](cross-compiler.md) builds;
* [a kit](#a-kit-for-another-host) or the tools of this tree, for a host other than the building machine.

**Run** means run on FreeBSD 15 on x86-64 with this tree; the arm64 programs ran on Alpine Linux in
`qemu-system-aarch64`. What is marked **not run** comes from the build's files.

## A program

`XCC` is `build/tools/xcc/xcc`, or the `xcc` of a folder that you moved.

### C

```sh
$XCC -t aarch64-aapcs --os=linux -o hello hello.c util.c              # run
$XCC -t aarch64-aapcs --os=linux -c -o util.o util.c                  # an object for xcc's link alone
```

**Give `--os`.** It sets the system's macros (`__linux__`, `_WIN32`, `__APPLE__`). Without it xcc takes the building
system's, and on FreeBSD that is none of them, also for a Linux target.

### C++

```sh
$XCC -t aarch64-aapcs --os=linux -o app app.cpp put.c                 # run: put.c calls printf for it
$XCC -t aarch64-aapcs -c -o part.o part.cpp                           # an ELF object
```

The object of `-c` is for the linker of a system toolchain (run on x86-64, with `cc main.c part.o`). Do not add
`--standalone` when the program calls a virtual function ([why](cross-compiler.md#no-runtime-at-all---standalone)).

### Rust

```rust
unsafe extern "C" { fn putchar(c: i32) -> i32; }
fn main() { let s = [111, 107, 10]; let mut i = 0; while i < 3 { unsafe { putchar(s[i]); } i += 1; } }
```

```sh
$XCC -t aarch64-aapcs --os=linux -o hello hello.rs                    # run
$XCC -t aarch64-aapcs --os=linux -o mix mix.rs say.c                  # run: Rust that calls C
```

### Objects and bitcode for the other targets

```sh
$XCC -t riscv64-lp64d --native --exe hello.img hello.c tools/xcc/libc/*.c
build/tools/cbcaot/cbcaot_rv64 hello.img > hello.o                    # run: an ELF object for RISC-V
$XCC -t i386-sysv --bitcode -o hello.lisp hello.c                     # run: the bitcode
$XCC --exe hello.img hello.c tools/xcc/libc/*.c                       # run: a program for the cbc machine's kit
```

The RISC-V object holds the program and the library. It needs cbcaot's runtime for RISC-V to run, and only a build on
a RISC-V machine makes one, so no RISC-V program was run.

### With CMake

```sh
cmake -S . -B out -G Ninja -DCMAKE_TOOLCHAIN_FILE=$XSPE/cmake/xcc.cmake -DXCC=$XCC \
    "-DCMAKE_C_FLAGS=-t aarch64-aapcs --os=linux"
cmake --build out                                                     # run: a C program and a static library
```

`XSPE` is this tree. The file makes xcc the C compiler; it has no C++ or Rust for CMake. Static libraries are made with
`xcc --ar`.

### Try the result

```sh
qemu-aarch64 ./hello                                                  # on Linux (not run)
```

On FreeBSD, `qemu-aarch64` runs FreeBSD's programs and not Linux's. Start a Linux kernel in `qemu-system-aarch64` with
the program in an initramfs.

## A kit for another host

Every build first makes `ctil`, a program of the building machine, and ctil writes the kit's C. A cross build compiles
only that C for the other machine. There are two ways.

### A toolchain file

For another unix system or CPU with a normal C compiler. The file for x86-64 Linux that was run on FreeBSD:

```cmake
set(CMAKE_SYSTEM_NAME Linux)
set(CMAKE_SYSTEM_PROCESSOR x86_64)
set(CMAKE_C_COMPILER /usr/local/llvm23/bin/clang)   # a full clang: FreeBSD's own has no headers for other systems
set(CMAKE_C_COMPILER_TARGET x86_64-redhat-linux)
set(CMAKE_SYSROOT /compat/linux)                    # Linux's headers and C library
set(CMAKE_EXE_LINKER_FLAGS_INIT -fuse-ld=lld)
set(CMAKE_FIND_ROOT_PATH_MODE_PROGRAM NEVER)
set(CMAKE_FIND_ROOT_PATH_MODE_LIBRARY ONLY)
set(CMAKE_FIND_ROOT_PATH_MODE_INCLUDE ONLY)
```

```sh
cmake -S . -B build-linux -G Ninja -DCMAKE_TOOLCHAIN_FILE=$PWD/linux.cmake -DXSPE_MACHINE=subleq \
    -DXSPE_HOST_CTIL=$PWD/build/tools/ctil/ctil
cmake --build build-linux --target kit                                # run
build-linux/kit.subleq.sq32.lle --input in.txt tests/sys/subleq/cat.num
```

| Option | What it does |
|---|---|
| `XSPE_HOST_CTIL` | a `ctil` that another build of the **same revision** made; without it the build makes its own |
| `XSPE_BUILD_CC` (or `CC_FOR_BUILD`, `HOSTCC`) | the building machine's compiler; else `cc`, `gcc` or `clang` of the PATH |
| `XSPE_BUILD_CFLAGS`, `XSPE_BUILD_LDFLAGS` | its flags; `CFLAGS` and `LDFLAGS` are the target's |
| `XSPE_COST_CPU`, `XSPE_CPU_MODEL` | the CPU that the kit runs on. `native` is the building machine's, so name the level or the features when the CPU differs |
| `XSPE_FILE_HOST`, `XSPE_NET_HOST`, `XSPE_WAIT_HOST` | `auto` may take `io_uring` for Linux. A kernel that refuses it needs `pread`, `sockets` and `epoll`, as Linux emulation on FreeBSD did |

A cross build makes no tests and no ctil for the target. It refuses FFmpeg and `XSPE_TOOLS_CC=xcc`. The rules are in
[ctil.md, "Cross builds"](../ctil.md#cross-builds).

### A platform

For a system that is not a unix. The building compiler stays CMake's compiler, there is no toolchain file, and the
platform's file compiles the kit alone. xcc writes for none of these systems yet (#6851,
[the kit's compiler](../run.md#the-kits-compiler)), so each recipe names `cc`.

| `XSPE_PLATFORM` | Host | Needs | Options | State here |
|---|---|---|---|---|
| `dos` | MS-DOS on IA-32 | clang, `ld.lld`, a 32-bit compiler-rt | `XSPE_HOST=i386`, `XSPE_I386_MODELS`, `XSPE_DOS_LIBDIR` | run: a `subleq` kit builds; DOS did not run it here. [run.md](../run.md#ms-dos) |
| `lv2` | PlayStation 3 | clang, `ld.lld` | `XSPE_GPU=sw` or `rsx` | run: a `ps1` kit builds, `subleq` does not. No console. [ps3-host.md](../ps3-host.md) |
| `horizon` | Switch | clang, `ld.lld`, `llvm-objcopy` | `XSPE_GPU=sw` | **does not build on an x86-64 machine.** [nx-host.md](nx-host.md#build) |
| `android` | Android | the NDK | `XSPE_ANDROID_NDK`, `XSPE_ANDROID_API`, `XSPE_ANDROID_ABI` | not run. [android.md](../android.md) |
| `win32` | Windows 98 SE | `i686-w64-mingw32-gcc` | `XSPE_HOST=i386`, `XSPE_WIN32_CC` | not run. [run.md](../run.md#windows-98) |

By clang (#6851):

```sh
cmake -S . -B build-dos -G Ninja -DCMAKE_C_COMPILER=clang -DXSPE_PLATFORM=dos -DXSPE_KIT_CC=cc -DXSPE_HOST=i386 \
    -DXSPE_I386_MODELS=i686 -DXSPE_GPU=sw -DXSPE_MACHINE=subleq -DXSPE_DOS_LIBDIR=/usr/lib32     # FreeBSD's path
cmake --build build-dos --target kit dosload
cmake -S . -B build-lv2 -G Ninja -DCMAKE_C_COMPILER=clang -DXSPE_PLATFORM=lv2 -DXSPE_KIT_CC=cc -DXSPE_GPU=sw \
    -DXSPE_MACHINE=ps1 -DXSPE_MODE=hle -DXSPE_MACHINE_INTERP=ON
cmake --build build-lv2 --target kit                                  # 5 min with 3 jobs
```
