<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/storage/dgdisk` — Data General Nova / Eclipse Disk & Tape Controllers

Programmed I/O (`DIA`/`DOA`/`DIB`/`DOB`/`DIC`/`DOC` with `N`/`S`/`C`/`P` pulses, Busy/Done flags, Interrupt Disable) and Data Channel (DMA) storage controllers for Data General Nova and Eclipse systems, modelled from `[SIMH]` (`NOVA/nova_dkp.c`, `nova_dsk.c`, `nova_mta.c`) and Data General Peripheral Technical References.

## Supported Controllers

- **DKP** (`+dgdisk-dkp+`): 4046 / 4231 / 6060 / 6061 Zebra moving-head disk controller (256-word sectors, 4 units, cylinder/surface/sector addressing, read/write/seek/recalibrate).
- **DKC** (`+dgdisk-dkc+`): 4019 fixed-head disk/drum controller (linear sector addressing, DMA read/write).
- **DP** (`+dgdisk-dp+`): 4047 Diablo moving-head disk controller.
- **MTA** (`+dgdisk-mta+`): 4030 / 6021 magnetic tape controller (read, write, rewind, forward/backspace record, write tape mark, erase, status flags).
