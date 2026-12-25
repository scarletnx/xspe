<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/io/dl11` — DEC DL11 / KL11 / DLV11 Asynchronous Serial Interface

Reusable DEC DL11 / KL11 / DLV11 asynchronous serial console and line interface (`:dev.io.dl11`):

- 16-bit register file (`RCSR`, `RBUF`, `XCSR`, `XBUF`) with break, framing, parity, and overrun error bits.
- 64-entry RX and TX FIFO rings with maintenance loopback (`XCSR.MAINT`), break injection (`XCSR.BRK`), and configurable transmit pacing (`dl11-tick`).
- Dataset/modem control lines (`DTR`, `RTS`, `CD`, `CTS`, `RI`, `DS-CHG`).
- Separate RX (`dev-irq` bit 0), TX (`dev-irq` bit 1), and Dataset (`dev-irq` bit 2) interrupts.

## References

- OpenSIMH (`[SIMH]`): `PDP11/pdp11_stddev.c`, `PDP11/pdp11_dl.c`.
- DEC *DL11 Asynchronous Line Interface Manual* (`[DL11]`), *PDP-11 Peripherals Handbook* (`[PDP11PER]`).

## Wiring

Instantiate with `make-dl11`, reset with `dl11-reset`, map the 8-byte register window to `dl11-read` / `dl11-write`, push received bytes with `dl11-receive` (or breaks with `dl11-receive-break`), drain transmitted bytes with `dl11-take-tx`, advance pacing with `dl11-tick`, and test `dl11-rx-irq-p` / `dl11-tx-irq-p` / `dl11-irq-p`.
