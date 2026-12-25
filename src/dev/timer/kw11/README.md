<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/timer/kw11` — DEC KW11-L, KW11-P, and VAX ICCS/NICR/ICR + TODR Clocks

Reusable DEC PDP-11 and VAX clock/timer block (`:dev.timer.kw11`) combining:

- **KW11-L** line-frequency clock (`LKS` at offset `#x00`): 50/60 Hz monitor (`MON` bit 7, write-0-to-clear) and interrupt enable (`IE` bit 6).
- **KW11-P** programmable real-time clock (`PCSR` `#x04`, `PCSB` `#x06`, `PCTR` `#x08`): 100 kHz, 10 kHz, line-frequency, and external-event (`kw11-ext-pulse`) rates; single-interval and repeat modes; up/down counting; `FIX` single-step; `DONE` and overflow `ERR` flags.
- **VAX Interval Timer & Time-of-Year Clock** (`kw11-vax-read` / `kw11-vax-write`): 32-bit `ICCS` (`RUN`, `XFR`, `SGL`, `IE`, `INT` W1C, `ERR` W1C), `NICR`, `ICR` (1 MHz microsecond counter), and `TODR` (100 Hz time-of-year register).

## References

- OpenSIMH (`[SIMH]`): `PDP11/pdp11_clk.c`, `PDP11/pdp11_pclk.c`, `VAX/vax_cpu1.c`.
- DEC *PDP-11 Peripherals Handbook* (`[PDP11PER]`), *VAX Architecture Reference Manual* (`[VAXARM]`, Chapter 8).

## Wiring

Instantiate with `make-kw11`, configure clock rate with `kw11-set-freq`, reset with `kw11-reset`, map PDP-11 registers to `kw11-read` / `kw11-write` (and VAX IPRs to `kw11-vax-read` / `kw11-vax-write`), advance virtual CPU cycles via `kw11-tick`, and check interrupts via `kw11-irq-p`, `kw11-lks-irq-p`, `kw11-p-irq-p`, and `kw11-iccs-irq-p`.
