<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/sys/arm/xilinx: Xilinx Zynq/Versal

Machine description for `arm/xilinx`.

<!-- modes -->
Modes: `lle` (`-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--model N` | none | hardware revision index when multiplexed (default 0) |
| `--entry ADDR` | none | override start address (default 0: ELF entry or board load address) |
| `--sd FILE` | none | optional SD/eMMC image for SDHCI0 |
