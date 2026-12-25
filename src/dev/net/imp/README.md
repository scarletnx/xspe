<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/net/imp` — BBN 1822 ARPANET IMP Host Interface

BBN Report 1822 ARPANET Interface Message Processor (IMP) full-duplex host interface supporting both MIT/DEC IMP11-A/B UNIBUS DMA registers and KA10/KS10/H316 word-oriented PIO framing, with Host/IMP Ready handshake lines, 32-bit and 96-bit 1822 leaders, padding, and automatic Ready-For-Next-Message (RFNM) synthesis.

## Registers (`defdevice imp`, 16 bytes, 16-bit LE, `:lanes t`)

| Offset | Register | Description |
| --- | --- | --- |
| `0x00` | `WCSR` | Host-to-IMP Output CSR (GO, EOM, HRDY, MCLR, XMA, IE, RDY, IRDY, IWR, ERR) |
| `0x02` | `WWC` | Output Word Count (2's complement) |
| `0x04` | `WBA` | Output Bus Address |
| `0x06` | `WDB` | Output Data Buffer (PIO word write) |
| `0x08` | `RCSR` | IMP-to-Host Input CSR (GO, EOM-RX, HRDY, MCLR, XMA, IE, RDY, IRDY, IWR, ERR) |
| `0x0A` | `RWC` | Input Word Count (2's complement) |
| `0x0C` | `RBA` | Input Bus Address |
| `0x0E` | `RDB` | Input Data Buffer (PIO word read) |

## References

- `[SIMH]` OpenSIMH `PDP11/pdp11_imp.c` and `PDP10/ka10_imp.c`
- `[BBN-1822]` BBN Report No. 1822, *Specifications for the Interconnection of a Host and an IMP*
