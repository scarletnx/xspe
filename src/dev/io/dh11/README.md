<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/io/dh11` — DEC DH11 / DHU11 / DHV11 / VH11 DMA Asynchronous Multiplexer

Reusable DEC DH11 / DHU11 / DHV11 / VH11 8/16-line DMA asynchronous serial multiplexer (`:dev.io.dh11`):

- 16-bit indirect per-line register window (`SCR`, `RBUF`/`TXCHAR`, `LPR`, `STAT`, `LCTRL`, `BAR1`, `BAR2`, `BCR`) selected by `SCR[3:0]`.
- 256-entry receive silo with framing/parity/overrun error flags and self-test diagnostic completion record (`#x7001` / `#x7003`) pushed on master reset (`SCR.MRESET`).
- 22-bit DMA transmit descriptor engine (`BAR2[5:0]:BAR1[15:0]` + `BCR` byte count reading guest physical memory via `dev-dma-read8`) plus single-character programmed TX (`TXCHAR`), loopback (`LCTRL.MAINT`), and per-line 32-byte TX queues.
- Separate RX (`dev-irq` bit 0) and TX (`dev-irq` bit 1) interrupts.

## References

- OpenSIMH (`[SIMH]`): `PDP11/pdp11_vh.c`.
- DEC *DHU11 Programmer's Manual* (`[DHU11]`), *DHV11 Technical Manual* (`[DHV11]`).

## Wiring

Instantiate with `make-dh11` (call `dh11-set-lines` with 8 for DHV11/VH11 or 16 for DH11/DHU11), reset with `dh11-reset`, map the 16-byte register window to `dh11-read` / `dh11-write`, push received bytes via `dh11-receive`, drain per-line TX queues via `dh11-take-tx`, advance DMA transfers via `dh11-tick`, and check `dh11-rx-irq-p` / `dh11-tx-irq-p` / `dh11-irq-p`.
