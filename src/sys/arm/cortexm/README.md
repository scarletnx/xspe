<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/sys/arm/cortexm: ARM Cortex-M Boards

Machine description for `arm/cortexm`.

<!-- modes -->
Modes: `lle` (`-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--model N` | none | hardware revision index when multiplexed (default 0) |
| `--entry ADDR` | none | override start address (default 0: ELF entry or vector 1) |
