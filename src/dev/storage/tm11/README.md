<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/storage/tm11` — DEC TM11 / TU10 and TS11 / TSV05 / TS05 Magnetic Tape Controllers

DEC TM11 / TU10 (7/9-track NRZI magtape, 8 drives) and TS11 / TSV05 / TS05 (packet-mode 1600 BPI magtape), using SIMH `.tap` 4-byte record length framing over `:dev.storage.blk`.

## Registers

- **`tm11`** (`defdevice tm11`, 16 bytes, 16-bit LE, `:lanes t`): `MTS` (`+00`), `MTC` (`+02`), `MTBRC` (`+04`), `MTCMA` (`+06`), `MTD` (`+08`), `MTRD` (`+0A`).
- **`ts11`** (`defdevice ts11`, 4 bytes, 16-bit LE, `:lanes t`): `TSDB` (`+00`), `TSSR` (`+02`).

## References

- `[SIMH]` OpenSIMH `PDP11/pdp11_tm.c`, `PDP11/pdp11_ts.c`, `sim_tape.c`
- `[DEC-TM11]` DEC DEC-11-HTMAA-D, *TM11/TU10 Magnetic Tape System Manual*
- `[DEC-TS11]` DEC EK-TS11-UG, *TS11 Magnetic Tape Subsystem User's Guide*
