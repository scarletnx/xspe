<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# Axis CRIS DevBoard (`src/sys/cris/axis`)

Package `SYS.AXISB`: Axis Communications ETRAX FS CRISv32 development board
over `src/isa/cris` (`crisv32`, `XSPE_CRIS_BUS`).

## Board revisions (`XSPE_AXISB_MODELS`)

| Model | Alias | Hardware | Memory & Peripherals |
| --- | --- | --- | --- |
| `dev88` (default) | `axis-dev88` | Axis DevBoard 88 (ETRAX FS) [ETRAXFS] | 64 MiB DDR SDRAM, 128 KiB SRAM, 8 MiB Flash, PIC, Timer0/1, SER0 UART, NAND/GPIO, Ethernet MAC |

Peripheral register blocks follow [ETRAXFS]. QEMU `axis-dev88` memory map,
peripheral base addresses and IRQ numbers are marked *(unverified)* citing
`[QEMU]`.

## Files

* `machine.cmake`, `files.cmake`: machine declaration, revision subscription and file list.
* `package.lisp`: `:sys.axisb` package and `axisb` machine model family.
* `model/dev88.lisp`: Axis DevBoard 88 ETRAX FS board model.
* `dev.lisp`: ETRAX FS PIC, Timer0/1, SER0 UART, NAND/GPIO control and Ethernet MAC.
* `mem.lisp`: `defbusmap` address decode wired to `isa.cris::cris-bus`.
* `load.lisp`: little-endian ELF32 (`EM_CRIS`) and raw binary loader.
* `main.lisp`: kit options, state registration and deterministic run loop.

<!-- modes -->
Modes: `lle` (`-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--model N` | none | select subscribed board revision index (default 0) |
| `--entry ADDR` | none | override start address (decimal or #x hex) |
| `--regs` | off | print R0..R15, CCS and PC at exit |
