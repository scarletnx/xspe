<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/sys/arm/vexpress: ARM Versatile Express

Machine description for `arm/vexpress`.

<!-- modes -->
Modes: `lle` (`-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--model N` | none | hardware revision index when multiplexed (default 0) |
| `--entry ADDR` | none | override start address (default 0: ELF entry or board load address) |
| `--pflash FILE` | none | optional NOR parallel flash image |
| `--sd FILE` | none | optional SD/MMC card image |
