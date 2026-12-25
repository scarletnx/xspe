<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/io/cr11` — DEC CR11 / CD11 Card Reader & LP11 / LPV11 Line Printer

Reusable DEC unit-record peripheral block (`:dev.io.cr11`) implementing:

- **CR11 / CD11 Hollerith Punched-Card Reader** (`cr11`):
  - 16-bit registers: `CRS` (`#x00`), `CRB1` (`#x02`, 12-bit Hollerith column image), `CRB2` (`#x04`, 8-bit DEC compressed Hollerith), `CRBA` (`#x06`, CD11 DMA address), `CRDB` (`#x08`, CD11 2's-complement column count).
  - 16-card x 80-column Hollerith card deck buffer (`cr11-load-col`, `cr11-commit-card`, `cr11-ascii-to-hollerith`, `cr11-compress-hollerith`).
  - Programmed column-by-column reading (CR11) and DMA card transfer (CD11 via `dev-dma-write16`).
- **LP11 / LPV11 Line Printer** (`lp11`, plus embedded LP registers at `#x10` `LPCS` / `#x12` `LPDB` inside `cr11` or standalone `make-lp11`):
  - `LPCS` (`IE` bit 6, `DONE` bit 7 RO, `ERR` bit 15 RO) and `LPDB` (7-bit ASCII output).
  - 132-column print line buffer with CR/LF/FF form-feed handling, page counter, and 256-byte output ring (`lp11-take-char`).

## References

- OpenSIMH (`[SIMH]`): `PDP11/pdp11_cr.c`, `PDP11/pdp11_lp.c`.
- DEC *CR11/CM11 Card Reader System Manual* (`[CR11]`), *CD11 Card Reader Manual* (`[CD11]`), *LP11 Line Printer Manual* (`[LP11]`).

## Wiring

Instantiate card reader with `make-cr11` (`cr11-read`/`cr11-write`/`cr11-tick`/`cr11-irq-p`) and standalone line printer with `make-lp11` (`lp11-read`/`lp11-write`/`lp11-tick`/`lp11-irq-p`).
