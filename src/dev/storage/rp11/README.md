<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/storage/rp11` — DEC RP11 (RP02/RP03) and MASSBUS RP/RM Disk Controllers

DEC MASSBUS disk controller (`rp11`: RH11/RH70/MBA with RP04, RP05, RP06, RP07, RM02, RM03, RM05, RM80 drives) and classic UNIBUS RP11-C (`rp11c`: RP02, RP03 drives), backed by `:dev.storage.blk`.

## Registers

- **`rp11`** (`defdevice rp11`, 64 bytes, 16-bit LE, `:lanes t`): `RPCS1` (`+00`), `RPWC` (`+02`), `RPBA` (`+04`), `RPDA` (`+06`), `RPCS2` (`+08`), `RPDS` (`+0A`), `RPER1` (`+0C`), `RPAS` (`+0E`), `RPLA` (`+10`), `RPDB` (`+12`), `RPMR` (`+14`), `RPDT` (`+16`), `RPSN` (`+18`), `RPOF` (`+1A`), `RPDC` (`+1C`), `RPCC` (`+1E`), `RPER2` (`+20`), `RPER3` (`+22`), `RPEC1` (`+24`), `RPEC2` (`+26`), `RPBAE` (`+28`), `RPCS3` (`+2A`).
- **`rp11c`** (`defdevice rp11c`, 16 bytes, 16-bit LE, `:lanes t`): `RPDS` (`+00`), `RPER` (`+02`), `RPCS` (`+04`), `RPWC` (`+06`), `RPBA` (`+08`), `RPCA` (`+0A`), `RPDA` (`+0C`).

## References

- `[SIMH]` OpenSIMH `PDP11/pdp11_rp.c`
- `[DEC-RP06]` DEC EK-RP056-UG, *RP05/RP06 Disk Drive User's Guide*
- `[DEC-RP11]` DEC EK-RP11C-MM, *RP11-C Disk Pack Drive Controller Maintenance Manual*
