<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/net/dmc11` — DEC DMC11 / DMR11 Synchronous DDCMP and DUP11 / KMC11 Synchronous Serial

DEC DMC11/DMR11 microcoded synchronous DDCMP network link (`dmc11`, `BSEL0..7` with `BASEI`/`CNTLI`/`BA/CC`/`BAO`/`CNTLO` queues) and DUP11/KMC11 synchronous bit/byte serial interface (`dup11`, `RXCSR`, `RXDBUF`/`PARCSR`, `TXCSR`, `TXDBUF`).

## Registers

- **`dmc11`** (`defdevice dmc11`, 8 bytes, 16-bit LE, `:lanes t`): `BSEL0..1` (`+00`), `BSEL2..3` (`+02`), `BSEL4..5` (`+04`), `BSEL6..7` (`+06`).
- **`dup11`** (`defdevice dup11`, 8 bytes, 16-bit LE, `:lanes t`): `RXCSR` (`+00`), `RXDBUF`/`PARCSR` (`+02`), `TXCSR` (`+04`), `TXDBUF` (`+06`).

## References

- `[SIMH]` OpenSIMH `PDP11/pdp11_dmc.c` and `PDP11/pdp11_dup.c`
- `[DEC-DMC11]` DEC EK-DMC11-TM, *DMC11 Network Link Technical Manual*
- `[DEC-DUP11]` DEC EK-DUP11-MM, *DUP11 Synchronous Line Interface Maintenance Manual*
