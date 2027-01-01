<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/os/linux: Linux's system calls

Guest ISAs and packages: `OS.LINUX.X86-64`, `.I386`, `.ARM` (EABI), `.A64`, `.RV64`, `.PPC64`, `.O32` (MIPS). Each
has its own table (`svc-decl`, `svc-decl-by-name`) and its own constants.

A machine composes it with `set(XSPE_MACHINE_OS linux)` and writes
`(define-unix-dispatch name linux-<isa>)` over its guest's registers, which the convention names
(`unix-conv-fact`). It gives the files with `unix-path-open`. A kit that runs on Linux takes its header from
`tools/osgen/osnums.lisp` (`--set unix_system=linux-x86-64`).

| File | What |
|---|---|
| `gen/*.lisp` | numbers and constants, by `tools/osgen/osgen.py` [OSGEN-LINUX]: do not edit |
| `linux.lisp` | the conventions [MANSYSCALL] and the systems, with their declared differences |
| `struct.lisp` | `struct stat` and `timespec` (64-bit, little-endian) |
| `cc.lisp`, `chead.lisp`, `stdio.lisp`, `libc/errname.c` | what Linux is to a C compiler (src/os/README.md), its own headers, and GNU's `__fpending` and `program_invocation_name` |
| `uapi.lisp` | the kernel's own interfaces as data: input, HID, DMA buffers, the framebuffer, DRM and io_uring; `chead.lisp` derives `<linux/...>` and `<drm/...>` from it, and the test `xcc_uapi` compares every number and place with a system's headers |
| `libc/event.c` | `<sys/epoll.h>` and `<sys/eventfd.h>`, by `syscall()` |
| `libc/shm.c` | `shm_open()` and `shm_unlink()`: files of `/dev/shm` |

Android's own HLE (`src/os/android`) has a Linux AArch64 dispatch of its own. It does not use these tables yet.

## Licence

Linux is GPL-2.0-only. xspe takes facts of its binary interface only (numbers, names, values, layouts) and writes
them in its own form. Do not copy text, code or comments of the kernel into this folder.
