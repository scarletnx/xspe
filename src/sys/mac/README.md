<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/sys/mac: Macintosh hardware family

`src/sys/mac/` groups Macintosh hardware boards across CPU generations under the 2-level
`src/sys/<family>/<board>/` layout ([docs/systems/machines.md](../../../docs/systems/machines.md#directory-layout-and-os-layers)).

## Boards

| Board | `XSPE_MACHINE` | Guest CPU | Status |
|---|---|---|---|
| [quadra800](quadra800/README.md) | `mac/quadra800` (short alias `quadra800`) | MC68000 / MC68020 / MC68030 / MC68LC040 / MC68040 (`src/isa/m68k`) | Active: 29 m68k Macintosh models (`XSPE_MAC_MODELS`: Compact 128K..Classic, SE/30, Classic II, Mac II..IIsi, LC..LC III, Quadra 610..950, PowerBook 100..540) with full Quadra 800 LLE (DJMEMC, VIA1/2 + CUDA/ADB/RTC, DAFB 1–24bpp, EASC, ESP SCSI + PDMA, SONIC, ESCC, SWIM2, NuBus) |

## Planned sibling boards

Future Macintosh hardware generations live beside `quadra800/` here and compose with OS layers under
[src/os/](../../os/README.md) (such as [src/os/darwin/](../../os/darwin/README.md)):

- **PowerPC Macintosh (`powermac`):** `src/isa/ppc` with Open Firmware (see `src/sys/ppc/mac/`).
- **Intel x86-64 Macintosh (`x86`):** `src/isa/x86` with EFI and Mach-O/Darwin.
- **Apple Silicon Macintosh (`silicon`):** `src/isa/a64`, `src/isa/agx`, `src/isa/mtl`/`src/isa/air`,
  AIC/DART/DCP/AGX hardware, and shared Darwin OS/HLE.
