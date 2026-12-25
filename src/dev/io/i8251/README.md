<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/io/i8251` — Intel 8251 / 8251A Programmable Communication Interface (USART)

Intel 8251 / 8251A USART modelled from `[SIMH]` (`Intel-Systems/i8251.c`) and the Intel 8251A Programmable Communication Interface Datasheet.

## Features

- Standard 2-port 8-bit register map (`C/nD` = offset 0 Data, offset 1 Control/Status) declared with `defdevice`, `defdevreg`, and `define-device-access`.
- Complete Mode -> Sync1 -> (Sync2) -> Command initialization state machine, with Internal Reset (`Command` bit 6) returning to Mode state.
- Full status register: `TxRDY` (bit 0), `RxRDY` (bit 1), `TxE` (bit 2), `PE` (bit 3), `OE` (bit 4), `FE` (bit 5), `SYNDET/BRKDET` (bit 6), and `DSR` (bit 7).
- Modem lines `DTR`, `RTS`, and `DSR`, synchronous hunt/sync-character detection, error reset, send-break, and 16-byte RX/TX FIFOs.
