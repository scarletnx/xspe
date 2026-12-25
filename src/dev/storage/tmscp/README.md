<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/storage/tmscp` — DEC TMSCP Tape Controller (TQK50 / TQK70 / TU81 / TK50 / TK70)

DEC Tape Mass Storage Control Protocol (TMSCP) UQSSP tape controller (TQK50, TQK70, TU81, TK50, TK70) with 4-step S1-S4 initialization, descriptor rings, and SIMH `.tap` record framing over `:dev.storage.blk`.

## Registers (`defdevice tmscp`, 4 bytes, 16-bit LE, `:lanes t`)

| Offset | Register | Description |
| --- | --- | --- |
| `0x00` | `IP` | Initialization and Polling (read polls command ring; write triggers reset to Step 1) |
| `0x02` | `SA` | Status, Address, and Purge (4-step init handshake S1-S4) |

## References

- `[SIMH]` OpenSIMH `PDP11/pdp11_tq.c`
- `[DEC-TMSCP]` DEC AA-EY64A-TK, *TMSCP Basic Tape Functions Manual*
