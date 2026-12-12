<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/sys/mac: Apple Macintosh (a skeleton)

**Future planning work.** Nothing of this machine is written yet. This README says what the
machine is, what xspe already has for it and where work can start. A build with
`-DXSPE_MACHINE=mac` stops at configure time (`machine.cmake`) and names what is missing.

The facts below are from general knowledge and are not checked against a source yet; each
becomes a cited entry in `docs/refs.md` when the area that uses it is written (`CLAUDE.md`).
"To check" marks the ones most in doubt.

CPU status: the CPU is in xspe.

## The hardware

Covers the Macintosh line across its four CPU architectures:

- **68k Macintosh (e.g. Quadra 800):** Motorola 68040 at 33 MHz (`src/isa/m68k`, model `m68040`,
  with FPU and MMU), 8–136 MiB DRAM, 1 MiB ROM (`$40800000`, overlaid at `$00000000`), DAFB
  on-board video (`$F9000000` VRAM / `$F9800000` RAMDAC CLUT), dual 6522 VIAs (`$50F00000` /
  `$50F02000`), NCR 53C96 SCSI, Z8530 SCC, NuBus, ADB; System 7.1 to Mac OS 8.1
- **PowerPC Macintosh:** PowerPC 601–G5 (`src/isa/ppc`), Open Firmware, Mac OS 8/9 and early Mac OS X
- **Intel Macintosh:** x86-64 (`src/isa/x86`), EFI, macOS (Mach-O x86_64)
- **Apple Silicon Macintosh (M1 through M5):** ARMv8.5-A / ARMv9-A AArch64 (`src/isa/a64`), Apple
  AGX GPU (`src/isa/agx`), Metal (`src/isa/mtl` / `src/isa/air`), unified memory, macOS (Mach-O arm64)

## What xspe has for it

- `src/isa/m68k` (model `m68040`), `src/isa/ppc`, `src/isa/x86`, `src/isa/a64`
- `src/isa/agx`, `src/isa/mtl`, `src/isa/air`

## What is missing, in order

1. **68k profile (Quadra 800):** memory map (`$00000000` RAM / ROM overlay, `$40800000` ROM),
   DAFB framebuffer + RAMDAC CLUT, VIA1/VIA2 timers and IRQs, SCSI, ADB, sound chip, RTC/PRAM,
   and LLE ROM boot
2. **Modern macOS HLE (Intel / Apple Silicon M1–M5):** Mach-O 64-bit loader (universal / fat
   binaries, `LC_DYLD_CHAINED_FIXUPS`), Darwin / `libSystem` syscalls, Objective-C runtime,
   Cocoa / `AppKit`, and Metal as a guest API (shared with `src/sys/ios`)
3. **Apple Silicon LLE:** AArch64 EL1–EL3, Apple AIC interrupt controller, DART IOMMU, ANS NVMe,
   DCP display coprocessor, and AGX command streams

## Quirks to keep in mind

- The 68040's FPU lacks the 68881's transcendental instructions: Mac OS traps them to software
- Apple Silicon macOS uses 16 KiB pages, `TPIDRRO_EL0` TLS slots, and Metal / AGX unified memory

## Inputs

- Local Macintosh ROMs, disk images, and Mach-O executables / `.app` bundles (local only)
- No game, ROM, BIOS, firmware or key goes into git; tests take them through `xspe_test_input`
  (`tests/input.cmake`) or are left out (`docs/tests.md`).

## Where to start

- `docs/design.md`, "Guests, hosts and machines": what a machine area holds and how a build selects it
- `src/sys/ps5`: a stub machine on an existing guest (`machine.cmake`, `package.lisp`, `main.lisp`, `README.md`)
- `src/sys/ios`: shares Darwin, Mach-O, Objective-C, and Metal/AGX work with macOS
- `docs/tests.md`: tests take their inputs through `xspe_test_input`, or are left out
- `CLAUDE.md`: describe, don't hack; refuse what is not described, by name; cite sources in `docs/refs.md`
- `docs/machines.md`: every machine and its state
