<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/storage/rl11` — DEC RL11 / RLV11 / RLV12 Cartridge Disk Controller

DEC RL11 (UNIBUS), RLV11 (Q-bus 18-bit), and RLV12 (Q-bus 22-bit) cartridge disk controller for RL01 (5 MB) and RL02 (10 MB) drives, backed by `:dev.storage.blk`.

## Registers (`defdevice rl11`, 16 bytes, 16-bit LE, `:lanes t`)

| Offset | Register | Description |
| --- | --- | --- |
| `0x00` | `RLCS` | Control and Status (DRDY, FUNC, BAE 17:16, IE, CRDY, DS, ERR, DE) |
| `0x02` | `RLBA` | Bus Address (bits 15:1) |
| `0x04` | `RLDA` | Disk Address (cylinder/head/sector or seek delta or GETSTAT command) |
| `0x06` | `RLMP` | Multipurpose (2's complement word count, drive status, 3-word header FIFO) |
| `0x08` | `RLBAE` | Bus Address Extension (22-bit DMA bits 21:16 on RLV12) |

## References

- `[SIMH]` OpenSIMH `PDP11/pdp11_rl.c`
- `[DEC-RL11]` DEC EK-RL012-UG, *RL01/RL02 Disk Subsystem User's Guide*
