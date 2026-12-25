<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/io/pc11` — DEC PC11 / PR11 High-Speed Paper-Tape Reader & Punch

Reusable DEC PC11 / PR11 high-speed paper-tape reader and punch (`:dev.io.pc11`):

- 16-bit register file (`PRS` `#x00`, `PRB` `#x02`, `PPS` `#x04`, `PPB` `#x06`).
- Reader (`PRS`/`PRB`): `RDR-ENB` (bit 0 action), `RIE` (bit 6), `DONE` (bit 7 RO), `BUSY` (bit 11 RO), `ERR` (bit 15 RO: no tape / EOF), 4096-byte input tape buffer, optional step delay.
- Punch (`PPS`/`PPB`): `PIE` (bit 6), `RDY` (bit 7 RO), `ERR` (bit 15 RO: offline / tape full), 4096-byte punch tape buffer, optional step delay.
- Separate Reader (`dev-irq` bit 0) and Punch (`dev-irq` bit 1) interrupts.

## References

- OpenSIMH (`[SIMH]`): `PDP11/pdp11_ptr.c`, `PDP11/pdp11_ptp.c`.
- DEC *PC11/PR11 Paper Tape Reader/Punch Manual* (`[PC11]`), *PDP-11 Peripherals Handbook* (`[PDP11PER]`).

## Wiring

Instantiate with `make-pc11`, reset with `pc11-reset`, map the 8-byte window to `pc11-read` / `pc11-write`, attach/feed reader tape via `pc11-attach-reader` / `pc11-feed-reader`, attach/drain punched tape via `pc11-attach-punch` / `pc11-take-punched`, advance pacing with `pc11-tick`, and test `pc11-reader-irq-p` / `pc11-punch-irq-p` / `pc11-irq-p`.
