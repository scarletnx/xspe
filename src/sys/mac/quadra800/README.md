<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/sys/mac/quadra800: 68k Macintosh Family (Quadra 800 default)

Full 68k Macintosh hardware family (`-DXSPE_MACHINE=mac/quadra800`, short alias
`-DXSPE_MACHINE=quadra800`) selectable via `-DXSPE_MAC_MODELS=<model>` (zero-cost
compile-time specialization for 1 model; runtime `--model N` multiplexing when
multiple models are subscribed). Default revision: **Macintosh Quadra 800**
(MC68040 @ 33 MHz, DJMEMC, DAFB 1/2/4/8/16/24bpp video & CLUT, dual 6522 VIA1/VIA2
with Egret/CUDA ADB & RTC/PRAM, EASC sound, NCR 53C96 ESP SCSI + PDMA, DP83932
SONIC Ethernet, Z85C30 ESCC, SWIM2 floppy, NuBus slots `9h`–`Eh` & super-slots).
See [src/sys/mac/README.md](../README.md) for the Macintosh family overview.

## Models (`XSPE_MAC_MODELS`, 29 m68k revisions)

- **Compact 68000 (24-bit bus, 512x342 1bpp):** `mac128k`, `mac512k`, `mac512ke`,
  `macplus` (NCR 5380 SCSI), `macse` (ADB), `macclassic`.
- **68020/68030 Desktops:** `macse30`, `macclas2`, `macii`, `maciix`, `maciicx`,
  `maciici` (RBV video), `maciifx` (OSS + dual IOPs), `maciisi` (RBV + Egret),
  `maclc` (V8), `maclc2` (V8), `maclc3` (Sonora).
- **68040 Quadra/Centris:** `quadra610`, `quadra650`, `quadra700`, `quadra800`
  (default), `quadra840av` (Civic + PSC + MACE), `quadra900` (dual ESP + IOPs),
  `quadra950`.
- **68k PowerBooks (PMU + LCD):** `pb100`, `pb140`, `pb170`, `pb180` (GSC 4bpp),
  `pb540` (MC68LC040, ESP, SONIC).

## Layout

| File | Role |
|---|---|
| `machine.cmake` | Revision subscription (`XSPE_MAC_MODELS`), CPU model derivation, `XSPE_M68K_BUS`, `vk`/`sw` presenter |
| `files.cmake` | Load order for the machine's description |
| `package.lisp` | `:sys.mac` package, `mac` machine model family, and exports |
| `model/*.lisp` | 29 m68k Macintosh `defmodel` revisions |
| `sched.lisp` | Model-scaled clocks, timing, and guest memory layout |
| `dafb.lisp` | DAFB video (`$F9800000`: 1/2/4/8/16/24bpp, CLUT, VBL IRQ, sense lines, Swatch) & Compact/LCD scan-out |
| `memc.lisp` | DJMEMC (`$50F0E000`), RBV/V8/Sonora (`$50F26000`/`$50F28000`), IIfx OSS/IOP, PSC, GSC |
| `adb.lisp` | Egret/CUDA MCU, classic ADB (virtual keyboard/mouse), Compact keyboard, PMU, RTC/PRAM |
| `asc.lisp` | ASC/EASC sound (`$50F14000`, 1 KiB ChA/ChB FIFOs, wavetable regs, VIA2 CB1 IRQ) |
| `scsi.lisp` | NCR 53C96 ESP SCSI (`$50F10000`) + PDMA (`$50F10100`) + virtual HD target 0 & NCR 5380 SCSI |
| `sonic.lisp` | DP83932C SONIC Ethernet (`$50F0A000`, IPL 3) + Apple MAC PROM (`$50F08000`) & MACE stub |
| `scc.lisp` | Zilog Z85C30 ESCC dual-channel serial (`$50F0C000`/`$50F04000`/`$9FFFF8`, IPL 4) |
| `swim.lisp` | SWIM2 / SWIM / IWM floppy controller (`$50F1E000`/`$DFE1FF`, IWM->ISM unlock) |
| `nubus.lisp` | NuBus standard slots (`$F9000000`–`$FEFFFFFF`) & super-slots (`$90000000`–`$EFFFFFFF`), Slot 9 Format Block |
| `via.lisp` | Dual 6522 VIA1/VIA2 (timers, shift register, PA4 ROM overlay, IPL priority encoder 7/4/3/2/1) |
| `mem.lisp` | Model-gated 24-bit / 32-bit `defbusmap` and `m68k-bus` hooks |
| `loader.lisp` | 64 KiB–1 MiB Macintosh ROM and flat 68k binary loader |
| `present.lisp`, `show.lisp` | Picture hashing and presenter hook |
| `loop.lisp`, `main.lisp` | Power-on reset, compile-time CPU dispatch, frame loop (`lib:run-until-frame-end`), and CLI options |

## Options

The options of every machine are in
[docs/run.md](../../../../docs/run.md#options-of-every-machine). This page has
the machine's own.

<!-- modes -->
Modes: `hle` (the default; `-DXSPE_MODE`), `lle`.

<!-- options -->
| Option | Default | |
|---|---|---|
| `--model N` | 0 | select subscribed Macintosh model index |
| `--frame-hash N` | 0: never | print a hash of the screen every N frames |
| `--entry ADDR` | 0: `$010000` or ROM reset | override start address in decimal |
| `--rom FILE` | none | optional 64 KiB–1 MiB Macintosh ROM image |

## Inputs

- Local Macintosh ROM images, disk images, and flat 68k binaries (local only).
  No ROM, OS image, firmware, or disk image goes into git ([docs/tests.md](../../../../docs/tests.md)).

## Tests

In a `mac/quadra800` (or `quadra800`) build (`tests/sys/mac/quadra800/tests.cmake`):

- `mac_dev`, `mac_low` / `lower_mac_low`, `mac_kit`.
