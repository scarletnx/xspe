<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/isa/vgavid: Standard VGA and Bochs VBE picture

The picture of a standard VGA with Bochs VBE extensions (package `:isa.vgavid`), described as pixel instructions (`DEFISA`, `src/core/grvpixel.lisp`). The device is `src/dev/video/vga`, used by `src/sys/q35` and `src/sys/xpsh266`.

## Files

| File | Role |
|---|---|
| `files.cmake` | Load order for `XSPE_VGAVID` |
| `package.lisp` | `:isa.vgavid` package and exports |
| `pixel.lisp` | `defisa screen`: blank, 8/9/16-dot text (font maps, 9th-dot repeat, blink, cursor), 16- and 4-colour planar, 256-colour chain-4, and Bochs VBE 8/15/16/24/32-bpp modes with 6- and 8-bit DAC and 16-colour Attribute Controller palette |

From the same instruction bodies come the processor executor (`screen-step`) and the graphics chip graph (`DEFINE-PIXEL-NODES` via `XSPE_MACHINE_PIXELS vgavid:screen`).
