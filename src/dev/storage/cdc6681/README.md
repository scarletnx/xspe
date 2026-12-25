<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/storage/cdc6681` — CDC 6681 / 6638 / 6603 / 7154 / 844 / 885 Disk & 607 / 669 / 679 Tape Controller

CDC 6681 Data Channel Converter with 6603/6638/7154/844/885 disk subsystems (64-word PRU = 320 12-bit words per sector) and 607/669/679 7/9-track magnetic tape controller, modelled from `[SIMH]` and Control Data 6681 / 7154 / 669 Hardware Reference Manuals.

## Features

- **Disk subsystem (6603 / 6638 / 7154 / 844 / 885):** 8 units, configurable cylinder/track/sector geometry, 12-bit channel function codes (select unit, seek cylinder/track/sector, read/write 64-word PRU sectors, format/verify, general & detailed status).
- **Magnetic tape subsystem (607 / 669 / 679):** 7-track BCD/binary and 9-track modes, density selection, 12-bit function codes (select unit, read, write, write tape mark, backspace record, rewind, rewind unload, status with BOT/EOF/EOT/write-enable/ready).
- Register interface declared with `defdevice`, `defdevreg`, and `define-device-access`, plus direct 12-bit PPU channel helpers (`cdc6681-func`, `cdc6681-in12`, `cdc6681-out12`).
