<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/os/cafe: Cafe OS, the Wii U's operating system

Package `:os.cafe` (`:cl :core :lib :isa.ppc`). The guest is a 32-bit PowerPC program with the EABI. The layer
names no board: the board gives the guest's memory, the screens and the pad as hooks
([src/os/README.md](../README.md)). No firmware is read or needed.

| File | Contents |
| --- | --- |
| `package.lisp` | the package and where the call thunks are |
| `svc.lisp` | every call, declared once with `defsvc-decl`: coreinit, gx2, vpad, kpad, proc_ui, mcp, uc, fs, save |
| `thread.lisp` | Cafe OS guest threads on `src/core/sched` (`OSCreateThread`, `OSResumeThread`, `OSJoinThread`, blocking sync) |
| `fs.lisp` | Cafe OS host filesystem (`/vol/content`) backed by `src/lib` `host-file-*` |
| `gx2.lisp` | GX2 surfaces, samplers, textures, fetch shaders, context state and display lists |
| `snd.lisp` | Cafe OS `sndcore2` (AX) audio renderer, device callbacks and DRCVS settings |
| `hle.lisp` | the board's hooks, the heap, `OSReport`, `OSScreen`, `defcafe`, the calls and the import lookup |

A program's function import (`.fimport_*`) of a symbol that no declaration names gets a deduplicated named stub thunk,
logs its symbol name once on first call (`--log 1`), and answers 0. A data import (`.dimport_*`) gets a guest RAM slot
at `+hle-data-base+`: known function-pointer exports hold their thunk address, and unknown symbols hold 0. A call's
number is the place of its thunk. Cafe OS does not give that number.

A board defines the `cafe-hw-*` functions of `hle.lisp`. It loads them after this layer
(`set(XSPE_MACHINE_OS cafe)`), and its run loop sends the thunk's `sc` to `cafe-dispatch`. The Wii U does this in
[src/sys/wiiu](../../sys/wiiu/README.md), `cafehw.lisp`.

The RPX and RPL loader is in the Wii U's directory (`loader.lisp`).
