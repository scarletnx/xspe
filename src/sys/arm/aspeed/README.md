<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/sys/arm/aspeed: ASPEED BMC

Machine description for `arm/aspeed`.

<!-- modes -->
Modes: `lle` (`-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--model N` | none | hardware revision index when multiplexed (default 0) |
| `--entry ADDR` | none | override start address (default 0: ELF entry or board load address) |
| `--flash FILE` | none | optional SPI/FMC flash image |
