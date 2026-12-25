<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/net/deqna` — DEC DEQNA / DELQA Q-bus Ethernet Controller

DEC DEQNA and DELQA Q-bus 10 Mbps Ethernet controllers with Station Address PROM (`SA0..SA5`), 22-bit BDL receive/transmit descriptor rings, 128-byte setup packet MAC/multicast filter, internal loopback, and IRQ delivery.

## Registers (`defdevice deqna`, 16 bytes, 16-bit LE, `:lanes t`)

| Offset | Read | Write |
| --- | --- | --- |
| `0x00`..`0x02` | `SA0`..`SA1` | Station address / DELQA mode |
| `0x04`..`0x06` | `SA2`..`SA3` | `RBDL-LO`, `RBDL-HI` (starts RX list) |
| `0x08`..`0x0A` | `SA4`..`SA5` | `XBDL-LO`, `XBDL-HI` (starts TX list) |
| `0x0C` | `VAR` | `VAR` (interrupt vector & DELQA mode) |
| `0x0E` | `CSR` | `CSR` (RE, SR, IE, XI, IL, EL, RI) |

## References

- `[SIMH]` OpenSIMH `PDP11/pdp11_xq.c`
- `[DEC-DEQNA]` DEC EK-DEQNA-UG, *DEQNA Ethernet User's Guide*
- `[DEC-DELQA]` DEC EK-DELQA-UG, *DELQA User's Guide*
