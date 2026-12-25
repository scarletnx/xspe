<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/storage/rx11` — DEC RX11 / RXV11 (RX01) and RX211 / RXV21 (RX02) Floppy Controllers

DEC RX11/RXV11 single-density (RX01, 128-byte sectors, PIO) and RX211/RXV21 double-density (RX02, 256-byte sectors, 18/22-bit DMA) floppy disk controllers (2 drives, 77 tracks x 26 sectors), backed by `:dev.storage.blk`.

## Registers

- **`rx11`** (`defdevice rx11`, 4 bytes, 16-bit LE, `:lanes t`): `RXCS` (`+00`), `RXDB` (`+02`).
- **`rx211`** (`defdevice rx211`, 4 bytes, 16-bit LE, `:lanes t`): `RX2CS` (`+00`), `RX2DB` (`+02`).

## References

- `[SIMH]` OpenSIMH `PDP11/pdp11_rx.c` and `PDP11/pdp11_ry.c`
- `[DEC-RX11]` DEC EK-RX01-MM, *RX8/RX11 Floppy Disk System Maintenance Manual*
- `[DEC-RX211]` DEC EK-RX02-UG, *RX02 Floppy Disk System User's Guide*
