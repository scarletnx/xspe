<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# PowerPC Mac (`src/sys/ppc/mac`)

Apple PowerPC Macintosh boards built on 32-bit PowerPC (`src/isa/ppc`, `broadway` with `:oea` and `XSPE_PPC_BUS`) and
xspe's `:role :machine` hardware revision model (`-DXSPE_PPCMAC_MODELS=...`).

## Models

| Revision | Machine | Hardware |
|---|---|---|
| `mac99` (default) | Apple PowerMac3,1 (Core99) | UniNorth PCI host bridge, KeyLargo MacIO, OpenPIC/MPIC (`dev/irq/mpic`), ESCC (`dev/io/z8530`), VIA-PMU (`dev/io/m6522` + `dev/input/adb`), ATA (`dev/storage/ata`), PCI VGA (`dev/video/vga`) |
| `g3beige` | Apple PowerMac G3 Beige (Gossamer) | Grackle MPC106 PCI host bridge, Heathrow MacIO & dual-bank PIC, ESCC (`dev/io/z8530`), CUDA VIA (`dev/io/m6522` + `dev/input/adb`), ATA (`dev/storage/ata`), PCI VGA (`dev/video/vga`) |

## Specifications and notes

- CHRP / NewWorld PowerPC Macintosh architecture, UniNorth, KeyLargo, Heathrow, and OpenPIC 1.2 from `[CHRP]` and
  `[OPENPIC]`.
- Zilog Z8530 ESCC (`dev/io/z8530`), MOS 6522 VIA (`dev/io/m6522`), ADB (`dev/input/adb`), ATA-6 (`dev/storage/ata`),
  and PCI VGA (`dev/video/vga`).
- QEMU-specific memory map windows, BAR defaults, and IRQ line assignments are marked `*(unverified)*` citing `[QEMU]`.

<!-- modes -->
Modes: `lle` (`-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--bios FILE` | none | optional OpenBIOS / NewWorld BootROM image (up to 1 MiB at FFF00000h) |
| `--entry ADDR` | none | override start address (default: ELF entry or FFF00100h) |
| `--frame-hash N` | none | print a hash of the screen every N frames (0: never) |
| `--model-index N` | none | subscribed ppcmac revision index (0 = default) |
