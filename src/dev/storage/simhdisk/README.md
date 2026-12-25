<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/storage/simhdisk` — S-100, Intel MDS, and DEC PDP-8/10 Storage Controllers

Unified mass-storage controller model covering classic S-100, Intel Multibus/MDS, and DEC PDP-8/10 disk interfaces from `[SIMH]` (`AltairZ80/altairz80_dsk.c`, `altairz80_hdsk.c`, `Intel-Systems/isbc202.c`, `PDP8/pdp8_rk.c`, `pdp8_rf.c`, `PDP10/pdp10_rp.c`).

## Supported Controllers

- **MITS 88-DCDD** (`+simhdisk-88dcdd+`): Altair 8" floppy controller (status/select, control/sector, 137-byte data port, 32 sectors/track, 77 tracks).
- **MITS 88-HDSK** (`+simhdisk-88hdsk+`): Altair Pertec hard-disk controller.
- **Tarbell FDC** (`+simhdisk-tarbell+`): WD1771/1791 S-100 single/double-density floppy controller (status/command, track, sector, data, extended port).
- **Intel iSBC 201 / 202** (`+simhdisk-isbc202+`): Multibus / MDS IOPB-driven floppy controller.
- **DEC RK8E** (`+simhdisk-rk8e+`): PDP-8 RK05 cartridge disk IOT interface (`DSKP`/`DCLR`/`DLAG`/`DLCA`/`DRST`/`DLDC`/`DMAN`).
- **DEC RF08 / DF32** (`+simhdisk-rf08+`): PDP-8 fixed-head disk controller.
- **DEC RP10 / RH20** (`+simhdisk-rh20+`): PDP-10 Massbus RP04/RP06 disk register interface (`CS1`, `WC`, `BA`, `DA`, `CS2`, `DS`, `ER1`, `DC`, `CC`, `DT`).
