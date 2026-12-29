<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# TriCore TriBoard (`src/sys/tricore/triboard`)

Package `SYS.TRIBRD`: two TriCore boards over `src/isa/tricore` (`XSPE_TRICORE_BUS`).

## Board revisions (`XSPE_TRIBRD_MODELS`)

| Model | QEMU's name | CPU | Memory and devices |
| --- | --- | --- | --- |
| `testbrd` (default) | `tricore_testboard` | TC1.6.2 (QEMU's `-cpu tc37x`; its default is a TC1796) | 2 MiB and 4 MiB external RAM, 48 KiB code and data RAM, PCP RAM, the test device |
| `tc277` | `KIT_AURIX_TC277_TRB` | TC1.6.1, CPU0 only | 4 MiB PFLASH, DFLASH0/1, OLDA, boot ROM, LMU, EMEM, the three CPUs' DSPR, PSPR, caches and tags, STM0, ASCLIN0, SCU, IR |

The memory maps are QEMU's (`hw/tricore/tricore_testboard.c`, `tc27x_soc.c`, [QEMU-TRICORE]). A CPU starts
at the ELF's entry as after reset, as in QEMU: the program makes its context list, its stack and its vector
tables itself.

**How a run ends.** On `testbrd` a 32-bit store to F0000000h, the test device, ends the kit with the stored
value as exit status, so QEMU's `tests/tcg/tricore` programs give the same status here. On `tc277`, where QEMU
has no such device, DEBUG ends the kit with D2 as status: the board starts as if a debugger were attached,
with DBGSR.DE 1 and SWEVT set to halt. A software reset request (SWRSTCON) ends it too.

## What is not there

- The TC277's CPU1 and CPU2 do not run, and with them no lockstep, no interrupt to another CPU (SRC.TOS not
  0) and no CPU start by the SCU. Their memories are RAM. QEMU has only CPU0 as well.
- QEMU's TC27x has no devices. STM0, ASCLIN0, SCU and IR here are from [TC27XUM] *(unverified: from
  memory)*: every register offset, reset value and module id of `dev.lisp`, the SRC node numbers, the clock
  and the chip id. Infineon's site did not give the manual to a script.
- WDTCPU0CON0.ENDINIT turns the CPU's ENDINIT protection on and off, but the password and the lock bit of
  its access sequence are not checked, no watchdog counts, and WDTSCON0 (SAFETY_ENDINIT) is not there.
- An access to nothing reads 0; the hardware's bus error traps (class 4) are not raised, as in QEMU.
- A store to the PFLASH does nothing, where QEMU's is RAM: its program and erase commands are not described.

## Files

* `machine.cmake`, `files.cmake`: machine declaration, revision subscription and file list.
* `package.lisp`: `:sys.tribrd` package and `tribrd` machine model family.
* `model/{testbrd,tc277}.lisp`: per-board descriptions.
* `dev.lisp`: the test device; STM0 64-bit timer, ASCLIN0 UART, SCU, IR 256-node router.
* `mem.lisp`: `defbusmap` address decode wired to `isa.tricore::tc-bus`.
* `load.lisp`: little-endian ELF32 (`EM_TRICORE`) and raw binary loader.
* `main.lisp`: kit options, start state, state registration and run loop.

<!-- modes -->
Modes: `lle` (`-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--model N` | none | select subscribed board revision index (default 0) |
| `--entry ADDR` | none | override start address (decimal or #x hex) |
| `--regs` | off | print D0..D15, A0..A15, PSW and PC at exit |
