<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# m68k ColdFire & NeXT (`src/sys/m68k/boards`)

Package `SYS.M68KB`: Freescale ColdFire V2/V4e evaluation boards (`mcf5208`,
`an5206`, `m5206e`, `m5475evb`, `firebee`), the MVME101 retro board (`mvme101`),
and the NeXTcube workstation (`nextcube`), over `src/isa/m68k` (`cfv2`/`cfv4e`
when loaded in `XSPE_M68K_MODELS`, or `m68040` fallback, with `XSPE_M68K_BUS`).

## Board revisions (`XSPE_M68KB_MODELS`)

| Model | Alias | Hardware | Peripherals |
| --- | --- | --- | --- |
| `mcf5208` (default) | `mcf5208evb` | Freescale M5208EVB (ColdFire V2 MCF5208) [MCF5208RM] | IPSBAR INTC0 (SIMR/CIMR), UART0–2, PIT0–1, FEC, CCM, 32 MiB SDRAM |
| `an5206` | `an5206` | Arnewsh 5206 (ColdFire V2 MCF5206) [MCF5206UM] | MBAR SIM/INTC, Timer1–2 (TMR/TRR/TCN/TER), UART1–2, 16 MiB SDRAM |
| `m5206e` | `m5206ec3` | Motorola M5206eC3 / M5206eLITE (MCF5206e) [MCF5206EUM] | MBAR SIM/INTC, Timer1–2, UART1–2, 8 KiB SRAM, 16 MiB DRAM, 2 MiB Flash |
| `m5475evb` | `m5475evb` | Freescale M5475EVB (ColdFire V4e MCF5475) [MCF5475RM] | MBAR INTC, Slice Timers SLT0–1, PSC0–2, FEC0, 32 KiB SRAM, 64 MiB DDR, Flash |
| `firebee` | `firebee` | Atari ColdFire Project FireBee (MCF5474/5475 V4e) [FIREBEE] | MBAR INTC/SLT/PSC/FEC, FireTOS ROM, Atari FPGA/ACIA I/O, 64 MiB RAM |
| `mvme101` | `mvme101` | Motorola MVME101-style 68k SBC | 16 MiB RAM, MC6850 ACIA (`dev/io/mc6850`) |
| `nextcube` | `next-cube` | NeXTcube (MC68040) [NEXTHW] | SCR1/SCR2, INT, Z8530 SCC (`dev/io/z8530`), NCR 53C90 SCSI (`dev/storage/scsi`), 1120x832 2bpp VRAM (`dev/video/fb`) |

QEMU board aliases and exact address/IRQ mappings are marked *(unverified)*
citing `[QEMU]`.

## Files

* `machine.cmake`, `files.cmake`: machine declaration, revision subscription and file list.
* `package.lisp`: `:sys.m68kb` package and `m68kb` machine model family.
* `model/{mcf5208,an5206,nextcube}.lisp`: per-board hardware descriptions.
* `dev.lisp`: ColdFire INTC/UART/PIT/FEC and NeXT SCR/INT/SCC/SCSI/Timer/VRAM devices.
* `mem.lisp`: `defbusmap` address decode and `isa.m68k` bus callbacks.
* `load.lisp`: big-endian ELF32 (`EM_68K`) and raw binary/ROM loader.
* `main.lisp`: kit options, video mode setup, state registration and run loop.

<!-- modes -->
Modes: `lle` (`-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--model N` | none | select subscribed board revision index (default 0) |
| `--entry ADDR` | none | override start address (decimal or #x hex) |
| `--rom FILE` | none | optional NeXTcube boot ROM image |
| `--regs` | off | print D0..D7, A0..A7, SR and PC at exit |
