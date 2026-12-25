<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/storage/tape3420` — IBM 2400 / 3420 / 3480 / 3490 Magnetic Tape Subsystem

Channel-attached 9-track magnetic tape control unit and drives (IBM 2803/3803 + 2400/3420, and 3480/3490 cartridge tape), modelled from `[SIMH]` (`Ibm360/ibm360_mt.c`), IBM 3803/3420 Component Description, and `[S370POP]`.

## Features

- Up to 8 tape units (`+tape3420-units+`) behind one control unit, with independent position, file/record counters, density/mode, write-ring protection, and 24-byte sense status.
- Full channel command (CCW) set: Read Forward (`0x02`), Read Backward (`0x0C`), Write (`0x01`), Write Tape Mark (`0x1F`), Forward/Backspace Block (`0x37`/`0x27`), Forward/Backspace File (`0x3F`/`0x2F`), Rewind (`0x07`), Rewind Unload (`0x0F`), Erase Gap (`0x17`), Mode Set (`0xC3`/`0xCB`/`0xD3`/`0xDB`), Sense (`0x04`, 24 bytes), Sense ID (`0xE4`, 7 bytes), and NOP (`0x03`).
- Framing for both SIMH `.tap` (4-byte LE leading/trailing record lengths, 0 = tape mark, `0xFFFFFFFF` = EOM, even-byte padding) and Hercules AWS/HET (6-byte block headers with BOR/TM/EOR flags; compressed HET blocks are refused once via `dev-refuse`).
- Register window declared with `defdevice`, `defdevreg`, and `define-device-access`, plus direct `tape3420-ccw` entry point for `:dev.bus.css` channel attachment.
