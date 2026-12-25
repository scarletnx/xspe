<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/storage/rk11` — DEC RK11 (RK05) and RK611 / RK711 (RK06 / RK07) Disk Controllers

DEC RK11 cartridge disk controller (8x RK05 drives, 203 cyl x 2 surf x 12 spt x 512B) and RK611/RK711 cartridge disk controller (8x RK06/RK07 drives, 411/815 cyl x 3 surf x 22 spt x 512B), backed by `:dev.storage.blk`.

## Registers

- **`rk11`** (`defdevice rk11`, 16 bytes, 16-bit LE, `:lanes t`): `RKDS` (`+00`), `RKER` (`+02`), `RKCS` (`+04`), `RKWC` (`+06`), `RKBA` (`+08`), `RKDA` (`+0A`), `RKDB` (`+0C`).
- **`rk611`** (`defdevice rk611`, 32 bytes, 16-bit LE, `:lanes t`): `HKCS1` (`+00`), `HKWC` (`+02`), `HKBA` (`+04`), `HKDA` (`+06`), `HKCS2` (`+08`), `HKDS` (`+0A`), `HKER` (`+0C`), `HKAS`/`HKOF` (`+0E`), `HKDC` (`+10`), `HKMR1` (`+12`), `HKDB` (`+14`), `HKMR2` (`+16`), `HKMR3` (`+18`), `HKEC1` (`+1A`), `HKEC2` (`+1C`).

## References

- `[SIMH]` OpenSIMH `PDP11/pdp11_rk.c` and `PDP11/pdp11_hk.c`
- `[DEC-RK11]` DEC EK-RK11D-MM, *RK11-D Disk Drive Control Maintenance Manual*
- `[DEC-RK611]` DEC EK-RK611-UG, *RK611/RK06 Disk Subsystem User's Guide*
