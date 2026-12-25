<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/io/ibm1403` — IBM 1403 / 3211 Line Printer & 2540 / 2501 / 3505 / 3525 Card Reader/Punch

Channel-attached IBM unit-record peripherals modelled from `[SIMH]` (`Ibm360/ibm360_lpr.c`, `ibm360_cdr.c`, `ibm360_cdp.c`), `[S370POP]`, and IBM 2821 / 1403 / 3211 / 2540 Component Descriptions.

## Features

- **IBM 1403 / 3211 Line Printer:** 132/150-column print line buffer, 144-line 12-channel Carriage Control Tape / FCB (channel 12 overflow sets Unit Exception), 240-byte UCS buffer, CCW write with space 0..3 lines or skip to channel 1..12, immediate space/skip, Load UCS, Load FCB, Fold/Unfold, Block/Unblock Data Check, Sense, and Sense ID.
- **IBM 2540 / 2501 / 3505 / 3525 Card Reader & Punch:** 80-column card deck buffers (up to 64 cards in reader hopper and 64 in punch stacker), stacker selection (1..3), Hollerith 12-bit <-> EBCDIC translation helpers, Feed/Read/Punch/Sense CCWs, and empty-hopper Unit Exception.
- Declared register interface via `defdevice`, `defdevreg`, and `define-device-access`, plus direct `ibm1403-ccw` channel entry point.
