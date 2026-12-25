<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/storage/ht11` — DEC MASSBUS TM02 / TM03 / TU16 / TE16 / TU45 / TU77 / TU78 Tape Controller

DEC MASSBUS magnetic tape formatter and transport controller (TM02/TM03 with TU16, TE16, TU45, TU77, TU78 slave transports, up to 8 units), using SIMH `.tap` 4-byte record framing over `:dev.storage.blk`.

## Registers (`defdevice ht11`, 64 bytes, 16-bit LE, `:lanes t`)

`HTCS1` (`+00`), `HTWC` (`+02`), `HTBA` (`+04`), `HTFC` (`+06`), `HTCS2` (`+08`), `HTDS` (`+0A`), `HTER` (`+0C`), `HTAS` (`+0E`), `HTCK` (`+10`), `HTDB` (`+12`), `HTMR` (`+14`), `HTDT` (`+16`), `HTSN` (`+18`), `HTTC` (`+1A`), `HTBAE` (`+1C`), `HTCS3` (`+1E`).

## References

- `[SIMH]` OpenSIMH `PDP11/pdp11_tu.c`
- `[DEC-TM02]` DEC EK-TM02-MM, *TM02 Magnetic Tape Formatter Maintenance Manual*
