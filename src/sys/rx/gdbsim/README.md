<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# Renesas RX GDBSim (`src/sys/rx/gdbsim`)

Package `SYS.RXGDB`: Renesas RX62N microcontroller GDBSim boards over
`src/isa/rx` (`rxv1`, `XSPE_RX_BUS`).

## Board revisions (`XSPE_RXGDB_MODELS`)

| Model | Alias | MCU | Internal SRAM | ROM / Flash | Data Flash | Ext SDRAM |
| --- | --- | --- | --- | --- | --- | --- |
| `rx62n7` (default) | `gdbsim-r5f562n7` | R5F562N7 | 64 KiB | 384 KiB (`#xFFFA0000`) | 32 KiB | 16 MiB |
| `rx62n8` | `gdbsim-r5f562n8` | R5F562N8 | 96 KiB | 512 KiB (`#xFFF80000`) | 32 KiB | 16 MiB |

Peripheral register layouts follow [RX62NHW] (Ch. 11 ICU, Ch. 20 TPU, Ch. 22
CMT, Ch. 28 SCI). QEMU board aliases and GDBSim external SDRAM layout are
marked *(unverified)* citing `[QEMU]`.

## Files

* `machine.cmake`, `files.cmake`: machine declaration, revision subscription and file list.
* `package.lisp`: `:sys.rxgdb` package and `rxgdb` machine model family.
* `model/{rx62n7,rx62n8}.lisp`: R5F562N7 and R5F562N8 MCU descriptions.
* `dev.lisp`: RX62N ICU, CMT0/1 compare-match timers, TPU0–5, SCI0–2 UARTs.
* `mem.lisp`: `defbusmap` address decode wired to `isa.rx::rx-bus`.
* `load.lisp`: little-endian ELF32 (`EM_RX`) and raw binary loader.
* `main.lisp`: kit options, state registration, interrupt delivery and run loop.

<!-- modes -->
Modes: `lle` (`-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--model N` | none | select subscribed board revision index (default 0) |
| `--entry ADDR` | none | override start address (decimal or #x hex) |
| `--regs` | off | print R0..R15, PSW and PC at exit |
