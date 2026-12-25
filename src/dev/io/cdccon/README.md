<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/io/cdccon` — CDC DD60 / 6602 / 6612 Dual-CRT Console & 405/415/512/580 Unit-Record Peripherals

CDC 6000 / Cyber 170 operator console (DD60 / 6602 / 6612 dual-CRT vector/character display and 6-bit Display Code keyboard) plus CDC 405 card reader, 415 card punch, and 512/580 line printer channel peripherals, modelled from `[SIMH]` and Control Data 6000 Console & Peripheral Hardware Manuals.

## Features

- **DD60 / 6602 / 6612 Dual-CRT Console:** Left/right CRT selection, small/medium/large character size, 9-bit X/Y coordinate addressing (0..511), 6-bit CDC Display Code character and dot plotting into a 1024-entry frame display list, and 64-byte keyboard FIFO.
- **CDC 405 Card Reader & 415 Card Punch:** 80-column 12-bit binary/Hollerith card hopper and punch stacker (16 cards each) streamed over the 12-bit channel.
- **CDC 512 / 580 Line Printer:** 136-column 6-bit Display Code line buffer with carriage control and 2048-byte printed output ring buffer.
- Register window declared with `defdevice` / `defdevreg` / `define-device-access`, plus direct 12-bit PPU channel helpers (`cdccon-func`, `cdccon-in12`, `cdccon-out12`).
