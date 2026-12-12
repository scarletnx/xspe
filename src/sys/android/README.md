<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/sys/android: Android phone (arm64 HLE)

The Android arm64 machine built on `src/isa/a64` (model `el0`, AArch64 at EL0) in HLE mode.

## What is described

- **CPU (`sched.lisp`, `loop.lisp`):** AArch64 EL0 (`el0` model, LP64, AAPCS64 calling convention),
  2.84 GHz core clock, 19.2 MHz generic timer (`CNTPCT_EL0` via `a64-counter`), 60 Hz VSync event,
  and `lib:run-until-frame-end` frame stepping.
- **64-bit guest address space & bionic TLS (`mem.lisp`):** 39-bit wide virtual address space
  (`host-wmem-reserve 39`, little-endian) with AOSP bionic `TPIDR_EL0` TLS slot layout
  (`TLS_SLOT_SELF`, `TLS_SLOT_THREAD_ID`, `TLS_SLOT_ERRNO`, `TLS_SLOT_BIONIC_TLS`,
  `TLS_SLOT_DTV`, `TLS_SLOT_STACK_GUARD`), 2 MiB stack, `sys_brk` heap (`10000000h`),
  bionic `malloc` heap (`20000000h`), and anonymous `mmap` arena (`40000000h`).
- **ELF64 / `ET_DYN` loader (`loader.lisp`):** Loads little-endian AArch64 ELF64 static
  executables (`ET_EXEC`), PIE executables and `lib/arm64-v8a/*.so` shared objects (`ET_DYN`),
  mapping `PT_LOAD` segments and applying `PT_DYNAMIC` `DT_RELA` / `DT_JMPREL` relocations
  (`R_AARCH64_RELATIVE`, `R_AARCH64_ABS64`, `R_AARCH64_GLOB_DAT`, `R_AARCH64_JUMP_SLOT`),
  binding undefined external symbols to bionic HLE thunk stubs (`SVC #<id>; RET`).
- **Linux AArch64 SVC & bionic HLE (`svc.lisp`):**
  - `SVC #0` dispatches Linux AArch64 `asm-generic/unistd.h` syscalls (`openat`, `close`, `read`,
    `write`, `writev`, `exit`, `exit_group`, `set_tid_address`, `futex`, `nanosleep`,
    `clock_gettime`, `sched_yield`, `uname`, `getpid`, `getppid`, `getuid`/`geteuid`/`getgid`/
    `getegid`, `gettid`, `brk`, `munmap`, `mmap`, `mprotect`, `getrandom`).
  - `SVC #<id>; RET` thunks provide bionic HLE hooks (`__android_log_print`, `__android_log_write`,
    `malloc`, `calloc`, `free`, `memcpy`, `memmove`, `memset`, `strlen`, `puts`, `exit`, `_exit`,
    `abort`, `__errno`, `__cxa_atexit`, `android_present_frame`).
- **Display (`present.lisp`, `show.lisp`):** Linear `RGBA8888` and `RGB565` display surface
  scan-out, frame hashing (`--frame-hash`), and presenter integration.

## What is not described yet

- APK / ZIP extraction and multi-library dynamic dependency loading (`DT_NEEDED`)
- Guest Vulkan 1.3 and OpenGL ES 3.2 API forwarding to the host presenter
- ART / DEX runtime and JNI bridge for `NativeActivity`
- SoC LLE mode (EL1–EL3, MMU, GIC, Snapdragon 865 / Adreno 650 / Exynos boot chain)

## Building and testing

```sh
cmake -B build-android -G Ninja -DXSPE_MACHINE=android -DXSPE_ENABLE_TESTING=ON
cmake --build build-android --target kit.android.el0.hle
ctest --test-dir build-android -R '^(android_|lower_android_)' --output-on-failure
```

## References

Cited in `docs/refs.md` under *Android arm64 HLE (src/sys/android)* (`[BIONIC-TLS]`,
`[LINUX-A64-ABI]`, `[AAELF64]`, `[AAPCS64]`).
