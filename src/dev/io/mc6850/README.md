<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/io/mc6850` — Motorola MC6850 Asynchronous Communications Interface Adapter (ACIA)

Motorola MC6850 ACIA used in MITS 88-2SIO, SWTPC 6800/6809 (MP-S), and classic 6800/6809/S-100 retro systems, modelled from `[SIMH]` (`AltairZ80/altairz80_sio.c`, `SWTP6800/swtp6800/mp-s.c`) and the Motorola MC6850 ACIA Datasheet.

## Features

- Standard 2-port 8-bit register map (`RS` = offset 0 Control/Status, offset 1 TDR/RDR) declared with `defdevice`, `defdevreg`, and `define-device-access`.
- Control register: clock divide / Master Reset (`CR1:CR0 = 11`), word select (`CR4:CR2`), transmitter control / RTS / TIE / break (`CR6:CR5`), and RIE (`CR7`).
- Status register: `RDRF` (bit 0), `TDRE` (bit 1, gated by `CTS`), `DCD` (bit 2, with carrier-loss latch cleared on Status+RDR read), `CTS` (bit 3), `FE` (bit 4), `OVRN` (bit 5), `PE` (bit 6), and `IRQ` (bit 7).
- 16-byte RX/TX FIFOs and interrupt line generation (`mc6850-irq-p`).
