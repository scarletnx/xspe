<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# TriCore TriBoard (`src/sys/tricore/triboard`)

Package `SYS.TRIBRD`: Infineon TriCore / AURIX boards over `src/isa/tricore`
(`tc161`, `XSPE_TRICORE_BUS`).

## Board revisions (`XSPE_TRIBRD_MODELS`)

| Model | Alias | Hardware | Memory & Peripherals |
| --- | --- | --- | --- |
| `testbrd` (default) | `tricore_testboard` | QEMU TriCore TestBoard | 2 MiB PFLASH, 1 MiB DFLASH, 2 MiB LMU, DSPR/PSPR, STM0, ASCLIN0, SCU, IR |
| `tc277` | `KIT_AURIX_TC277_TFT` | Infineon AURIX TC277 TFT Kit [TC27XUM] | 4 MiB PFLASH0/1, 384 KiB DFLASH0, 32 KiB Boot ROM, LMU, DSPR/PSPR, STM0, ASCLIN0, SCU, IR |

Hardware register contracts follow [TC27XUM] (Ch. 7 SCU, Ch. 16 IR, Ch. 19
ASCLIN, Ch. 22 STM). QEMU board aliases and testboard sizing are marked
*(unverified)* citing `[QEMU]`.

## Files

* `machine.cmake`, `files.cmake`: machine declaration, revision subscription and file list.
* `package.lisp`: `:sys.tribrd` package and `tribrd` machine model family.
* `model/{testbrd,tc277}.lisp`: per-board hardware descriptions.
* `dev.lisp`: STM0 64-bit timer, ASCLIN0 UART, SCU clock/reset/WDT, IR 256-node router.
* `mem.lisp`: `defbusmap` address decode wired to `isa.tricore::tc-bus`.
* `load.lisp`: little-endian ELF32 (`EM_TRICORE`) and raw binary loader.
* `main.lisp`: kit options, CSA pool setup, state registration and run loop.

<!-- modes -->
Modes: `lle` (`-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--model N` | none | select subscribed board revision index (default 0) |
| `--entry ADDR` | none | override start address (decimal or #x hex) |
| `--regs` | off | print D0..D15, A0..A15, PSW and PC at exit |
