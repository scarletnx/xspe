<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/net/deuna` — DEC DEUNA / DELUA UNIBUS Ethernet Controller

DEC DEUNA and DELUA UNIBUS 10 Mbps Ethernet controllers with `PCSR0..3`, port commands (`GETPCBB`, `GETCMD`, `PDMD`, `STOP`), Port Control Block (PCB) functions, 18-bit TX/RX descriptor rings, multicast filtering, loopback, and statistics counters.

## Registers (`defdevice deuna`, 8 bytes, 16-bit LE, `:lanes t`)

| Offset | Register | Description |
| --- | --- | --- |
| `0x00` | `PCSR0` | Port Control/Status 0 (PCMD 3:0, INTE 4, INTR 7, W1C status interrupts 15:8) |
| `0x02` | `PCSR1` | Port Status 1 (port state 3:0, controller ID 7:4) |
| `0x04` | `PCSR2` | Port Control Block Base low 16 bits (`PCBB[15:0]`) |
| `0x06` | `PCSR3` | Port Control Block Base high 2 bits (`PCBB[17:16]`) |

## References

- `[SIMH]` OpenSIMH `PDP11/pdp11_xu.c`
- `[DEC-DEUNA]` DEC EK-DEUNA-UG, *DEUNA User's Guide*
- `[DEC-DELUA]` DEC EK-DELUA-UG, *DELUA User's Guide*
