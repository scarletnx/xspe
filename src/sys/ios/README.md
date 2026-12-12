<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/sys/ios: Apple iOS (a skeleton)

**Future planning work.** Nothing of this machine is written yet. This README says what the
machine is, what xspe already has for it and where work can start. A build with
`-DXSPE_MACHINE=ios` stops at configure time (`machine.cmake`) and names what is missing.

The facts below are from general knowledge and are not checked against a source yet; each
becomes a cited entry in `docs/refs.md` when the area that uses it is written (`CLAUDE.md`).
"To check" marks the ones most in doubt.

CPU status: the CPU is in xspe.

## The hardware

- CPU: Apple A-series ARMv8-A / ARMv9-A AArch64 cores (and earlier 32-bit ARMv7 A-series)
- GPU: Apple AGX (G13+ unified shaders) and earlier PowerVR SGX/Rogue GPUs
- OS: Darwin / XNU kernel, Mach-O binaries and `dyld` shared cache, Objective-C / Swift runtime,
  `UIKit` / `CoreFoundation` / `Metal` / `OpenGL ES`

## What xspe has for it

- `src/isa/a64` (AArch64 at EL0) and `src/isa/a32` (32-bit ARM)
- `src/isa/agx` (Apple AGX shader ISA) and `src/isa/mtl` / `src/isa/air` (Metal / AIR)

## What is missing, in order

1. HLE (the priority): Mach-O 64-bit loader (`LC_SEGMENT_64`, `LC_DYLD_CHAINED_FIXUPS`, rebase/bind),
   Darwin / `libSystem` syscalls and TLS (`TPIDRRO_EL0`), and minimal Objective-C runtime hooks
2. Metal (and legacy OpenGL ES) as guest APIs mapped onto the host GPU backend
3. Core frameworks (`Foundation`, `CoreGraphics`, `UIKit`, `AudioToolbox`, `GameController`)
4. LLE: AArch64 EL1–EL3, Apple AIC interrupt controller, DART IOMMU, NVMe/ANS, and AGX command streams

## Quirks to keep in mind

- Darwin ARM64 uses `TPIDRRO_EL0` for thread-local storage slots and `x18` reserved by the platform ABI
- Chained fixups and PAC (Pointer Authentication) strips/signs in modern ARM64e Mach-O binaries

## Inputs

- Local decrypted `.ipa` / Mach-O executables and firmware images (local only)
- No app, ROM, firmware or key goes into git; tests take them through `xspe_test_input`
  (`tests/input.cmake`) or are left out (`docs/tests.md`).

## Where to start

- `docs/design.md`, "Guests, hosts and machines": what a machine area holds and how a build selects it
- `src/sys/ps5`: a stub machine on an existing guest (`machine.cmake`, `package.lisp`, `main.lisp`, `README.md`)
- `src/sys/mac`: shares Darwin, Mach-O, Objective-C, and Metal/AGX work with macOS
- `docs/tests.md`: tests take their inputs through `xspe_test_input`, or are left out
- `CLAUDE.md`: describe, don't hack; refuse what is not described, by name; cite sources in `docs/refs.md`
- `docs/machines.md`: every machine and its state
