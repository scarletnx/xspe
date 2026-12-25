<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/storage/tu58` — DEC TU58 DECtape II and TC11 / TU56 DECtape Controllers

DEC TU58 DECtape II radial-serial-packet (RSP) cartridge tape (`tu58`, 2 drives x 512 blocks of 512 bytes) and classic TC11 / TU56 bidirectional block-addressed DECtape (`tc11`, 8 drives x 578 blocks of 512 bytes), backed by `:dev.storage.blk`.

## Registers

- **`tu58`** (`defdevice tu58`, 8 bytes, 16-bit LE, `:lanes t`): DL11 serial port `RCSR` (`+00`), `RBUF` (`+02`), `XCSR` (`+04`), `XBUF` (`+06`), plus direct byte helpers `tu58-send-byte` / `tu58-recv-byte` / `tu58-rx-ready-p` for VAX console storage IPRs.
- **`tc11`** (`defdevice tc11`, 16 bytes, 16-bit LE, `:lanes t`): `TCST` (`+00`), `TCCM` (`+02`), `TCWC` (`+04`), `TCBA` (`+06`), `TCDT` (`+08`).

## References

- `[SIMH]` OpenSIMH `PDP11/pdp11_td.c` and `PDP11/pdp11_tc.c`
- `[DEC-TU58]` DEC EK-0TU58-UG, *TU58 DECtape II User's Guide*
- `[DEC-TC11]` DEC DEC-11-HTCA-D, *TC11 DECtape System Manual*
