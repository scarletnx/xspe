<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# MicroBlaze Boards (`src/sys/mblaze/boards`)

Package `SYS.MBLAZE`: AMD/Xilinx MicroBlaze embedded FPGA boards over
`src/isa/microblaze` (`XSPE_MICROBLAZE_BUS`), sharing `dev/io/uart` (16550A)
and `dev/storage/pflash` (CFI parallel flash).

## Board revisions (`XSPE_MBLAZE_MODELS`)

| Model | Alias | Hardware | Peripherals |
| --- | --- | --- | --- |
| `s3adsp` (default) | `petalogix-s3adsp1800` | Spartan-3A DSP 1800A | XPS INTC, XPS Timer, XPS UARTLite, 16 MiB CFI Flash, 64 MiB DDR2 |
| `ml605` | `petalogix-ml605` | Virtex-6 ML605 | AXI INTC, AXI Timer, AXI UART16550 (`dev/io/uart`), 16 MiB CFI Flash, 64 MiB DDR3 |
| `zynqpmu` | `xlnx-zynqmp-pmu` | Zynq UltraScale+ MPSoC PMU | PMU ROM/RAM, PMU I/O Module (IOM: PIT1–4, UART, IRQ) [ZYNQMPTRM] |

Peripheral register contracts follow [XILINTC], [XILTMR], [XILUARTL],
[PC16550D], and [ZYNQMPTRM]. QEMU board aliases, memory maps and IRQ assignments
are marked *(unverified)* citing `[QEMU]`.

## Files

* `machine.cmake`, `files.cmake`: machine declaration, revision subscription and file list.
* `package.lisp`: `:sys.mblaze` package and `mblaze` machine model family.
* `model/{s3adsp,ml605,zynqpmu}.lisp`: per-board hardware descriptions.
* `dev.lisp`: Xilinx INTC, XPS/AXI Timer, UARTLite, AXI 16550A wrapper, CFI Flash, ZynqMP PMU IOM.
* `mem.lisp`: `defbusmap` address decode and `isa.microblaze` bus callbacks.
* `load.lisp`: ELF32 (`EM_MICROBLAZE`) and raw binary loader.
* `main.lisp`: kit options, state registration and deterministic run loop.

<!-- modes -->
Modes: `lle` (`-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--model N` | none | select subscribed board revision index (default 0) |
| `--entry ADDR` | none | override start address (decimal or #x hex) |
| `--regs` | off | print R0..R31, MSR and PC at exit |
