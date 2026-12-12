<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/sys/android: Android phone (a skeleton)

**Future planning work.** Nothing of this machine is written yet. This README says what the
machine is, what xspe already has for it and where work can start. A build with
`-DXSPE_MACHINE=android` stops at configure time (`machine.cmake`) and names what is missing.

The facts below are from general knowledge and are not checked against a source yet; each
becomes a cited entry in `docs/refs.md` when the area that uses it is written (`CLAUDE.md`).
"To check" marks the ones most in doubt.

CPU status: the CPU is in xspe.

## The hardware

- CPU: ARMv8-A / ARMv8.2-A AArch64 cores (e.g. Qualcomm Snapdragon 865 / SM8250 Kryo 585 as in
  the Samsung Galaxy S20+ 5G: 1 Cortex-A77-based at 2.84 GHz, 3 at 2.42 GHz, 4 Cortex-A55-based
  at 1.8 GHz; or Exynos 990 / 2200+ SoCs)
- Memory: 4–12 GiB LPDDR4X / LPDDR5
- GPUs by SoC (for LLE / raw GPU targets):
  - Qualcomm Snapdragon: Adreno (`src/isa/adreno` has the a6xx–a8xx family; e.g. Adreno 650 on
    Snapdragon 865, Adreno 830 on Snapdragon 8 Elite) plus Hexagon DSP (`src/isa/hexagon`, e.g.
    Hexagon 698)
  - International Exynos up to 990: Arm Mali (e.g. Mali-G77 Valhall; `src/isa/mali` has the
    Valhall tables, no G77 model or kbase interface yet)
  - Exynos 2200 and later: Samsung Xclipse (AMD RDNA `src/isa/rdna`, models `xclipse920`,
    `xclipse940`, `xclipse950` behind Samsung's sgpu driver)
- OS: Android: the bionic libc and its linker, the ART runtime for Java/Kotlin code
- Graphics as guest APIs (HLE): Vulkan 1.3 and OpenGL ES 3.2 (the last GLES version; there is no 3.3)

## What xspe has for it

- `src/isa/a64` (AArch64 at EL0)
- `src/isa/adreno`, `src/isa/mali`, `src/isa/rdna`, `src/isa/hexagon`
- `src/isa/jvm` and `src/sys/jvm` (a JVM, not ART/DEX)
- `src/isa/vk`: Vulkan described as an ISA (a host so far)

## What is missing, in order

1. HLE (the priority): an ELF loader for an APK's native libraries (`lib/arm64-v8a`) and bionic
   described as HLE (`libc`, `libm`, `libdl`, `liblog`, the linker's symbols)
2. Vulkan 1.3 as a guest API, passed to the host's Vulkan (future work)
3. OpenGL ES 3.2 as a guest API (future work)
4. The Java side: DEX and ART, or JNI only for native games (`NativeActivity`) at first
5. LLE (Snapdragon 865 / Galaxy S20+ 5G and similar SoCs): AArch64 at EL1–EL3 (system registers,
   MMU, exceptions, GIC, generic timer), ARMv8.2 extensions, SoC boot chain (PBL/XBL/QSEE/ABL/Linux),
   SMMU, UFS storage, Adreno 650 model/command streams

## Quirks to keep in mind

- bionic's TLS layout and its slots (`TPIDR_EL0`), which Android's libraries read directly
- 64-bit `long`, LP64; the AAPCS64 calling convention for HLE hooks
- For LLE targets, the boot ROM, firmware images and keys are required and are local only; secure
  boot checks signatures at every stage

## Inputs

- APKs, and for LLE targets local boot ROM / firmware images (local only)
- No game, ROM, BIOS, firmware or key goes into git; tests take them through `xspe_test_input`
  (`tests/input.cmake`) or are left out (`docs/tests.md`).

## Where to start

- `docs/design.md`, "Guests, hosts and machines": what a machine area holds and how a build selects it
- `src/sys/ps5`: a stub machine on an existing guest (`machine.cmake`, `package.lisp`, `main.lisp`, `README.md`)
- `docs/isa.md`: how an ISA is described, for a CPU xspe does not have yet
- `docs/tests.md`: tests take their inputs through `xspe_test_input`, or are left out
- `CLAUDE.md`: describe, don't hack; refuse what is not described, by name; cite sources in `docs/refs.md`
- `docs/machines.md`: every machine and its state
