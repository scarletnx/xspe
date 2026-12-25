<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/soc/spg290` — Sunplus SPG290 SoC Device Collection

Reusable Sunplus SPG290 (S+core7) SoC peripheral blocks (`:dev.soc.spg290`) used by the
Mattel HyperScan (`src/sys/hyperscan/`) and other SPG29x TV-game / embedded boards.

## Hardware sources and licence boundary

Hardware facts (108 MHz S+core7 CPU clock, `0x1FFFFFFF` physical bus mask, 64 KiB
peripheral windows at `0x08xxxxxx`, TVE at `0x08030000`, LCD/Display at `0x08040000`,
MIU at `0x08070000` with status at `+005Ch`, Buffer/DMA at `0x08090000`, Timers at
`0x08160000` with `0x400` channel stride, Clock Controller at `0x08210000`, sprite
even/odd control & attribute layout, `spg290_i2c`, and SPU 4096-sample DAC FIFO with
IRQ vector 63) are gathered from MAME (`src/mame/tvgames/spg29x.cpp` / `hyperscan.cpp`,
BSD-3-Clause `[MAME]`) and public SPCE3200 / SPG290 memory-map summaries. Every Lisp file
here is written from scratch in xspe's declarative static subset. Register bases and
sub-register bit layouts not directly confirmed against a primary Sunplus SPG290 datasheet
are marked `*(unverified)*`.

## Blocks

| File | Block | Physical Base (`& 0x1FFFFFFF`) | Notes |
| --- | --- | --- | --- |
| `ppu.lisp` | PPU / TVE / LCD (`spg-ppu`) | `0x08000000` / `0x08030000` / `0x08040000` | 320×240 & 640×480 RGB555/RGB565/YUV422 framebuffer + 2 BG tilemaps + 256 sprites + 256-entry palette |
| `sysclk.lisp` | MIU (`spg-miu`) & Clock/PLL/WDT (`spg-clk`) | `0x08070000` / `0x08210000` | SDRAM/Flash ready (`+005Ch` `[MAME]`), 108 MHz PLL, clock gates, watchdog |
| `dma.lisp` | APBDMA / Buffer (`spg-dma`) | `0x08090000` | 4-channel DMA with 8/16/32-bit widths and completion IRQs |
| `spu.lisp` | SPU (`spg-spu`) | `0x080B0000` *(unverified)* | 16-channel PCM8/PCM16/IMA-ADPCM + 4096×16-bit DAC ping-pong FIFO (IRQ 63 `[MAME]`) |
| `gpio.lisp` | GPIO & Controllers (`spg-gpio`) | `0x080C0000` *(unverified)* | Ports A–F + dual 14-button/joystick serial shift interface |
| `cdide.lisp` | CD-ROM / IDE / ATAPI (`spg-cdide`) | `0x080D0000` *(unverified)* | ATA/ATAPI taskfile + SCSI PACKET commands over `lib:iso` + CD-DMA |
| `serial.lisp` | UART / SPI / I2C (`spg-uart`, `spg-spi`, `spg-i2c`) | `0x080E0000` *(unverified)* | UART console, SPI master, and `spg290_i2c` master for RFID reader |
| `intc.lisp` | INTC (`spg-intc`) | `0x080F0000` *(unverified)* | 64-source priority interrupt controller |
| `timer.lisp` | Timers (`spg-timer`) | `0x08160000` `[MAME]` | 6 programmable prescaled timers at `0x400` stride |
| `soc.lisp` | `spg290-soc` | — | Composed SoC container with zero package globals |

## Contract

- **Zero package globals:** All state lives in `defstruct` instances inheriting from `:dev`.
- **Declarative registers:** Every MMIO window uses `defdevice`, `defdevreg`, and `define-device-access`.
- **No `machine.cmake` or host specifics:** Board wiring lives in `src/sys/hyperscan/`.
