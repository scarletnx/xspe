<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# Nios II Boards (`src/sys/nios2/boards`)

Package `SYS.NIOS2B`: Intel/Altera Nios II FPGA boards over `src/isa/nios2`
(`r1`, `XSPE_NIOS2_BUS`), sharing `dev/io/uart` (16550A).

## Board revisions (`XSPE_NIOS2B_MODELS`)

| Model | Alias | Hardware | Peripherals |
| --- | --- | --- | --- |
| `m50ghrd` (default) | `10m50-ghrd` | Intel/Altera MAX 10 10M50 GHRD | 64 MiB DDR3, TCM, MMU, Interval Timer, JTAG UART, 16550A UART (`dev/io/uart`), SysID, IIC |
| `nommu` | `nios2-generic-nommu` | Generic Nios II No-MMU | 32 MiB SDRAM, Interval Timer, JTAG UART, Avalon UART, IIC |

Peripheral register layouts follow [ALTERAIP] and [PC16550D]. QEMU board
aliases, address maps and IRQ lines are marked *(unverified)* citing `[QEMU]`.

## Files

* `machine.cmake`, `files.cmake`: machine declaration, revision subscription and file list.
* `package.lisp`: `:sys.nios2b` package and `nios2b` machine model family.
* `model/{m50ghrd,nommu}.lisp`: per-board hardware descriptions.
* `dev.lisp`: Altera Interval Timer, JTAG UART, Avalon UART, 16550A wrapper, System ID.
* `mem.lisp`: `defbusmap` address decode wired to `isa.nios2::nios2-bus`.
* `load.lisp`: little-endian ELF32 (`EM_ALTERA_NIOS2`) and raw binary loader.
* `main.lisp`: kit options, state registration and deterministic run loop.

<!-- modes -->
Modes: `lle` (`-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--model N` | none | select subscribed board revision index (default 0) |
| `--entry ADDR` | none | override start address (decimal or #x hex) |
| `--regs` | off | print R0..R31, STATUS and PC at exit |
