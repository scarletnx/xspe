<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/storage/mscp` — DEC MSCP Disk Controller (UDA50 / RQDX1-3 / KDA50 / KDB50 / RUX50)

DEC Mass Storage Control Protocol (MSCP) UQSSP disk controller supporting the UDA50 (UNIBUS), RQDX1/RQDX2/RQDX3 (Q-bus), KDA50, KDB50, and RUX50 controllers over `:dev.storage.blk`.

## Registers (`defdevice mscp`, 4 bytes, 16-bit LE, `:lanes t`)

| Offset | Register | Description |
| --- | --- | --- |
| `0x00` | `IP` | Initialization and Polling (read polls command ring; write triggers hard reset to Step 1) |
| `0x02` | `SA` | Status, Address, and Purge (4-step init handshake S1-S4 and controller status) |

## References

- `[SIMH]` OpenSIMH `PDP11/pdp11_rq.c`
- `[DEC-MSCP]` DEC AA-L619A-TK, *Mass Storage Control Protocol Basic Disk Functions Manual*
- `[DEC-UDA50]` DEC EK-UDA50-UG, *UDA50 Programmer's Documentation Kit*
