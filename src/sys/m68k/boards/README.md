<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# m68k ColdFire & NeXT (`src/sys/m68k/boards`)

Package `SYS.M68KB`: Freescale ColdFire V2 evaluation boards (`mcf5208`,
`an5206`) and the NeXTcube workstation (`nextcube`), over `src/isa/m68k`
(`m68040` with `XSPE_M68K_BUS`). ColdFire boards run on the 32-bit VBR-capable
`m68040` core model until a dedicated ColdFire ISA_A+ CPU model is added;
ColdFire-only MAC/EMAC opcodes are not present.

## Board revisions (`XSPE_M68KB_MODELS`)

| Model | Alias | Hardware | Peripherals |
| --- | --- | --- | --- |
| `mcf5208` (default) | `mcf5208evb` | Freescale M5208EVB [MCF5208RM] | IPSBAR INTC0, UART0–2, PIT0–1, FEC, 32 MiB SDRAM |
| `an5206` | `an5206` | Arnewsh 5206 (MCF5206) [MCF5206UM] | MBAR SIM/INTC, Timer1–2, UART1–2, 16 MiB SDRAM |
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
