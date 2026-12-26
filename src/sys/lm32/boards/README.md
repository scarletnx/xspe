<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# LatticeMico32 Boards (`src/sys/lm32/boards`)

Package `SYS.LM32B`: LatticeMico32 FPGA boards and the Milkymist One SoC over
`src/isa/lm32` (`XSPE_LM32_BUS`), sharing `dev/storage/pflash` (CFI parallel
flash).

## Board revisions (`XSPE_LM32B_MODELS`)

| Model | Alias | Hardware | Peripherals |
| --- | --- | --- | --- |
| `evr` (default) | `lm32-evr` | LatticeMico32 EVR [LM32SYS] | 32 MiB CFI Flash, 64 MiB RAM, LM32 UART, Timer0–1, SysCtl |
| `uclinux` | `lm32-uclinux` | LatticeMico32 uClinux | 32 MiB CFI Flash, 64 MiB RAM, LM32 UART, Timer0–2, SysCtl |
| `milkymst` | `milkymist` | Milkymist One SoC [MILKYMIST] | 32 MiB CFI Flash, 64 MiB SDRAM, Milkymist UART, SysCtl (Timer0–1, GPIO, SysID) |

Peripheral contracts follow [LM32SYS] and [MILKYMIST]. QEMU board aliases,
memory maps and IRQ numbers are marked *(unverified)* citing `[QEMU]`.

## Files

* `machine.cmake`, `files.cmake`: machine declaration, revision subscription and file list.
* `package.lisp`: `:sys.lm32b` package and `lm32b` machine model family.
* `model/{evr,uclinux,milkymst}.lisp`: per-board hardware descriptions.
* `dev.lisp`: LM32 UART/Timer/SysCtl, Milkymist UART/SysCtl, CFI Flash wrapper.
* `mem.lisp`: `defbusmap` address decode wired to `isa.lm32::lm32-bus`.
* `load.lisp`: big-endian ELF32 (`EM_LATTICEMICO32`) and raw binary loader.
* `main.lisp`: kit options, state registration and deterministic run loop.

<!-- modes -->
Modes: `lle` (`-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--model N` | none | select subscribed board revision index (default 0) |
| `--entry ADDR` | none | override start address (decimal or #x hex) |
| `--regs` | off | print R0..R31, IE, EBA and PC at exit |
