<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/io/ibm3270` — IBM 3270 / 3274 Display Controller & 3215 / 1052 Console

Local channel-attached IBM 3270 / 3274 display controller (Models 2, 3, 4, and 5) plus IBM 3215 / 1052 console typewriter mode, modelled from `[SIMH]` (`Ibm360/ibm360_con.c`, `ibm360_com.c`), IBM 3270 Data Stream Programmer's Reference, and `[S370POP]`.

## Features

- **3270 / 3274 local channel CCWs:** Write (`0x01`), Erase/Write (`0x05`), Erase/Write Alternate (`0x0D`), Read Buffer (`0x02`), Read Modified (`0x06`), Read Modified All (`0x0E`), Erase All Unprotected (`0x0F`), Write Structured Field (`0x11`, Read Partition Query), Sense (`0x04`), Sense ID (`0xE4`), NOP (`0x03`).
- **3270 Data Stream orders & WCC:** Reset, Sound Alarm, Keyboard Restore, Reset MDT; SBA (12-bit 6+6 EBCDIC table and 14-bit binary addressing), SF, SFE, IC, RA, EUA, PT, GE.
- **EBCDIC screen buffer & AID keys:** 4096-cell EBCDIC screen + per-cell attribute flag array, Enter/PF1..PF24/PA1..PA3/Clear/SysReq AID generation with channel Attention (`0x80`).
- **3215 / 1052 console typewriter mode:** Write without CR (`0x01`), Write with Auto-CR (`0x09`), Read Inquiry (`0x0A`), Audible Alarm (`0x0B`), with EBCDIC TX/RX line buffers.
