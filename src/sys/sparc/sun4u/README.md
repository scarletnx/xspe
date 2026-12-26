<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# SPARC64 sun4u / sun4v (`src/sys/sparc/sun4u`)

Sun 64-bit SPARC v9 sun4u, sun4v, and UltraSPARC T1/T2 Niagara platforms built on `src/isa/sparc` (`sparcv9` with
64-bit I/D-MMU, TBA trap stack, and ASI spaces) and xspe's `:role :machine` revision model (`-DXSPE_SUN4U_MODELS=...`).

## Models

| Revision | Architecture | Hardware |
|---|---|---|
| `sun4u` (default) | Sun UltraSPARC IIi (sun4u) | Sabre (U2P) + Simba PCI bridges (`dev/bus/pci`), EBus NS16550A (`dev/io/uart`), MC146818 RTC (`dev/timer/rtc`), CMD646 ATA (`dev/storage/ata`), PCI VGA (`dev/video/vga`), OpenBIOS PROM (`dev/storage/pflash`) |
| `sun4v` | Sun UltraSPARC sun4v | sun4v Hypervisor API traps (`ta 0x80`..`0x86`), Sabre/Simba PCI, NS16550A, RTC, ATA, VGA, OpenBIOS PROM |
| `niagara` | Sun Fire T2000 (UltraSPARC T1/T2) | sun4v Hypervisor API traps, IOB/NCU registers, NS16550A console (`0x1F10000000`), RTC, OpenBIOS/OBP PROM |

## Specifications and notes

- SPARC v9 Architecture Manual (`[SPARC9]`), UltraSPARC IIi User's Manual (`[US2I-UM]`), UltraSPARC Architecture
  2005 / sun4v Hypervisor API (`[SUN4V-HV]`), National Semiconductor PC16550D (`[PC16550D]`), MC146818 (`[MC146818]`),
  ATA-6 (`[ATA6]`), and PCI VGA.
- QEMU-specific Sabre/Simba/EBus/Niagara physical MMIO windows and default PCI slot assignments are marked
  `*(unverified)*` citing `[QEMU]`.

<!-- modes -->
Modes: `lle` (`-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--bios FILE` | none | optional OpenBIOS / OBP PROM image (up to 4 MiB) |
| `--entry ADDR` | none | override start address |
| `--frame-hash N` | none | print a hash of the screen every N frames (0: never) |
| `--model-index N` | none | subscribed sun4u revision index (0 = default) |
