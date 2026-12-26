<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# SuperH R2D-PLUS / SHIX

Renesas SuperH SH-4 (`sh4`, little-endian) machine family (`:role :machine` family `r2d`,
selected via `-DXSPE_R2D_MODELS`) with full `XSPE_SH_BUS` bus routing:

* **`r2d`** (default): Renesas RTS7751R2D Plus (`SH7751R`, SH-4 little-endian), 64 MiB
  SDRAM (`0x0C000000`), 16 MiB CFI parallel flash (`0x00000000`, `dev/storage/pflash`),
  R2D FPGA IRL/IRQ & power/CF controller (`0x04000000`), Silicon Motion SM501 display
  controller & 8 MiB VRAM (`0x10000000`, MMIO `0x13E00000`), CompactFlash ATA IDE
  (`0x14001000` / `0x14000800`, `dev/storage/ata`), SH7751R PCI host bridge
  (`0xFE200000`, `dev/bus/pci`), and SH7750/SH7751R on-chip P4 peripherals (CCN, RTC,
  INTC, TMU0..2, SCIF serial console).
* **`shix`**: SHIX 2.0 minimal SH7750 board (`0x00000000` 64 KiB ROM, `0x08000000` 16 MiB
  SDRAM, `0x0C000000` 16 MiB SDRAM, and SH7750 on-chip P4 peripherals; no FPGA, SM501,
  PCI, or CF/ATA).

## Models and multiplexing

```sh
# Single-model zero-cost builds:
cmake -S . -B build-r2d  -G Ninja -DXSPE_MACHINE=sh/r2d -DXSPE_R2D_MODELS=r2d
cmake -S . -B build-shix -G Ninja -DXSPE_MACHINE=sh/r2d -DXSPE_R2D_MODELS=shix

# Multiplexed build (--board 0=r2d, 1=shix):
cmake -S . -B build-sh   -G Ninja -DXSPE_MACHINE=sh/r2d -DXSPE_R2D_MODELS="r2d;shix"
```

## References

* Renesas SH-4 Software Manual `[SH4SM]`
* Renesas SH7751 / SH7751R Hardware Manual `[SH7751R]` *(unverified)*
* Renesas RTS7751R2D Plus (R2D-PLUS) Board Manual `[R2DPLUS]` *(unverified)*
* Silicon Motion SM501 Databook `[SM501]` *(unverified)*
* QEMU `hw/sh4/r2d.c`, `hw/sh4/shix.c`, `hw/sh4/sh7750.c`, `hw/display/sm501.c` `[QEMU]` *(unverified)*

<!-- modes -->
Modes: `lle` (`-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--bios FILE` | none | boot flash/ROM image mapped at 0x00000000 (0xA0000000 P2) |
| `--board N` | none | subscribed board model index when multiplexed (0=r2d, 1=shix) |
| `--commit [NAME]` | none | commit disk overlays into their images before the run |
| `--hda FILE` | none | disk image for hda (writes go to overlay) |
| `--hda-rw FILE` | none | read-write disk image for hda (written in place) |
| `--hdb FILE` | none | disk image for hdb (writes go to overlay) |
| `--hdb-rw FILE` | none | read-write disk image for hdb (written in place) |
