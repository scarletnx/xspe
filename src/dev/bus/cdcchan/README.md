<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/bus/cdcchan` — CDC 6000 / Cyber 170 / 180 & 3000 / 1604 I/O Channel Controller

12-bit PPU I/O channel controller (channels `00..37` octal = 0..31) for CDC 6000 / Cyber 170 / 180 and 12/24/48-bit I/O channel multiplexer for CDC 3000 / 1604, modelled from `[SIMH]` (`CDC1700` / `CDC1604` / `DtCyber` channel conventions) and CDC 6000 / Cyber 170 Hardware Reference Manual.

## Features

- 32 channels (`00..37` octal) with independent Active, Full/Empty, Flag, Error/Parity, Interrupt-Enable, Width (12/24/48-bit), Function word, Equipment tag, and 48-bit Data register.
- Authentic PPU channel operations: `cdcchan-acn` (Activate), `cdcchan-dcn` (Disconnect), `cdcchan-fan` (Function Word), `cdcchan-ian` (Input Word), `cdcchan-oan` (Output Word), `cdcchan-active-p` (`AJM`/`IJM`), `cdcchan-full-p` (`FJM`/`EJM`), parity computation, and equipment status.
- Controller register window declared with `defdevice` / `defdevreg` / `define-device-access`, plus `defbusmap cdcchan-bus` mapping all 32 channel slots and controller registers.
