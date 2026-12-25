<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/io/dz11` — DEC DZ11 / DZV11 / DZQ11 Asynchronous Serial Multiplexer

Reusable DEC DZ11 (8-line) and DZV11/DZQ11 (4-line) asynchronous serial multiplexer (`:dev.io.dz11`):

- Authentic shared-offset 16-bit register file: `CSR` (`#x00`), `RBUF` (RO) / `LPR` (WO) (`#x02`), `TCR` (`#x04`), `MSR` (RO) / `TDR` (WO) (`#x06`).
- 64-entry receive silo with silo alarm (`SAE`/`SA` triggering at 16 entries) and per-entry overrun/framing/parity error flags.
- Round-robin transmitter scanner (`MSE`, `TLINE`, `TRDY`) with per-line 16-byte TX queues, break flags, and `MAINT` loopback.
- Modem control (`TCR` DTR, `MSR` Carrier Detect / Ring Indicator) and separate RX/TX interrupts.

## References

- OpenSIMH (`[SIMH]`): `PDP11/pdp11_dz.c`.
- DEC *DZ11 Asynchronous Multiplexer Technical Manual* (`[DZ11]`), *DZV11 Asynchronous Multiplexer Technical Manual* (`[DZV11]`).

## Wiring

Instantiate with `make-dz11` (call `dz11-set-lines` with 4 for DZV11/DZQ11 or 8 for DZ11), reset with `dz11-reset`, map the 8-byte window to `dz11-read` / `dz11-write`, inject received characters via `dz11-receive`, drain per-line transmitted bytes via `dz11-take-tx`, drive modem inputs via `dz11-set-modem`, advance scanner/pacing via `dz11-tick`, and check `dz11-rx-irq-p` / `dz11-tx-irq-p` / `dz11-irq-p`.
