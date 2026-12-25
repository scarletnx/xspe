<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/bus/unibus` — DEC UNIBUS & Q-bus Adapter (UBA/QBA)

Reusable DEC UNIBUS and Q-bus adapter model (`:dev.bus.unibus`) covering:

- 18-bit UNIBUS (`0760000..0777777` I/O page) and 22-bit UNIBUS/Q-bus (`017760000..017777777` I/O page) address decoding.
- PDP-11/70 31-entry 22-bit UNIBUS Map Registers (`UMR0..UMR30`, 8 KiB pages), VAX-11/780 DW780 496-entry UBA Map Registers (512-byte pages) + UBA control/status/BDP/BRRVR registers, and 22-bit Q-bus 8192-entry QMR scatter-gather page map.
- NPR DMA address translation (`unibus-dma-translate`) and 8/16-bit DMA transfers into physical memory (`dev-dma-*`).
- BR4–BR7 interrupt priority arbitration (up to 64 vector slots across 4 priority levels) with highest-level / lowest-slot vector grant.
- BPOK, DCLO, and ACLO power-fail signal tracking.

## References

- OpenSIMH (`[SIMH]`): `PDP11/pdp11_io.c`, `PDP11/pdp11_io_lib.c`, `VAX/vax780_uba.c`, `VAX/vax_io.c`.
- DEC *PDP-11 UNIBUS Design Description* (`[UNIBUS]`), *VAX-11/780 Hardware Handbook* (`[VAX780HB]`), *MicroVAX II Q22-Bus Technical Manual* (`[QBUS]`).

## Wiring

Instantiate with `make-unibus`, select bus mode with `unibus-set-mode`, reset with `unibus-reset`, map the DW780 UBA window via `unibus-read` / `unibus-write` (or PDP-11/70 UMRs via `unibus-umr-read` / `unibus-umr-write`, Q-bus map via `unibus-qmr-read` / `unibus-qmr-write`), register I/O page device windows via `unibus-attach-window`, raise/acknowledge BR4–BR7 interrupts via `unibus-irq-raise` / `unibus-irq-ack`, and translate/execute NPR DMA via `unibus-dma-read16` / `unibus-dma-write16`.
