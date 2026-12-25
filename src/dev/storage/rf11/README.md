<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/storage/rf11` — DEC RF11 (RS11) and RC11 (RS64) Fixed-Head Disk Controllers

DEC RF11 (RS11 fixed-head disk, up to 8 platters x 512 KiB) and RC11 (RS64 fixed-head disk, up to 4 platters x 128 KiB), backed by `:dev.storage.blk`.

## Registers

- **`rf11`** (`defdevice rf11`, 16 bytes, 16-bit LE, `:lanes t`): `DCS` (`+00`), `WC` (`+02`), `CMA` (`+04`), `DAR` (`+06`), `DAE` (`+08`), `DBR` (`+0A`), `MA` (`+0C`), `ADS` (`+0E`).
- **`rc11`** (`defdevice rc11`, 16 bytes, 16-bit LE, `:lanes t`): `RCLA` (`+00`), `RCDA` (`+02`), `RCER` (`+04`), `RCCS` (`+06`), `RCWC` (`+08`), `RCCA` (`+0A`), `RCMN` (`+0C`), `RCDB` (`+0E`).

## References

- `[SIMH]` OpenSIMH `PDP11/pdp11_rf.c` and `PDP11/pdp11_rc.c`
- `[DEC-RF11]` DEC DEC-11-HRFA-D, *RF11/RS11 Fixed-Head Disk System Manual*
- `[DEC-RC11]` DEC DEC-11-HRCA-D, *RC11/RS64 Disk System Manual*
