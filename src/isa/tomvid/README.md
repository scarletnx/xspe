<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/isa/tomvid: Atari Jaguar Tom 320x240 picture

The 320 x 240 picture of the Atari Jaguar Tom video controller and Object Processor bitmap spans (package `:isa.tomvid`), described as pixel instructions (`DEFISA`, `src/core/grvpixel.lisp`). The machine is `src/sys/jaguar`.

## Files

| File | Role |
|---|---|
| `files.cmake` | Load order for `XSPE_TOMVID` |
| `package.lisp` | `:isa.tomvid` package and exports |
| `pixel.lisp` | `defisa screen`: background (VIDEN off / CRY16 / RGB16 / VARMOD) and per-line Object Processor bitmap spans (8bpp CLUT, 16bpp CRY16/RGB16, 24bpp direct) |

From the same instruction bodies come the processor executor (`screen-step`) and the graphics chip graph (`DEFINE-PIXEL-NODES` via `XSPE_MACHINE_PIXELS tomvid:screen`).
