<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/net/ni` — DEC VAX / MicroVAX Ethernet (SGEC and DEBNA / DEBNI)

DEC Second Generation Ethernet Controller (`ni` / SGEC on MicroVAX 3100/4000 and VAX 4000: `NICSR0..NICSR15`, 16-byte TX/RX descriptor rings, 128-byte setup frame 16-entry MAC filter, loopback) and DEBNA / DEBNI VAXBI Ethernet controller (`debna`).

## Registers

- **`ni`** (`defdevice ni`, 64 bytes, 32-bit LE, `:lanes t`): `NICSR0` (`+00`) through `NICSR15` (`+3C`).
- **`debna`** (`defdevice debna`, 64 bytes, 32-bit LE, `:lanes t`): `PCR` (`+00`), `PSR` (`+04`), `PDR` (`+08`), `PQB` (`+0C`), `INTR` (`+10`), `MACLO` (`+14`), `MACHI` (`+18`), `RXQ` (`+1C`), `TXQ` (`+20`).

## References

- `[SIMH]` OpenSIMH `VAX/vax_xs.c`
- `[DEC-SGEC]` DEC *SGEC (Second Generation Ethernet Controller) Technical Manual*
- `[DEC-DEBNA]` DEC EK-DEBNA-UG, *DEBNA/DEBNI VAXBI Ethernet Adapter User's Guide*
