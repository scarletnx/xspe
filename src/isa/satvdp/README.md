<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/isa/satvdp: what the Saturn's two video display processors draw

The drawing of the Saturn's VDP1 and VDP2 as instructions (package `:isa.satvdp`). The machine is `src/sys/saturn`: the
registers, the walk through the VDP1's command table and the interrupts are there.

| File | What it holds |
|---|---|
| `vdp1.lisp` | the VDP1's erase, polygon, normal/scaled/distorted sprites, polylines and lines: `VDP1-SETUP`/`VDP1-ROW`/`VDP1-PIXEL` programs for rectangle fills and normal sprites across all 6 colour modes (`CM=0..5`), plus shared texel/clipping/quad rasterizers (`1h`..`7h`) |
| `loops.lisp`, `line.lisp` | the pixel's rules as loops over 64 pixels, which the kit's build writes out, and the drawing by them |
| `vdp2.lisp` | `deflayers vdp2`: back colour, NBG0/1 bitmaps (256/32768/16.77M `XBGR8888`, `N0BMSZ`/`N1BMSZ`, `TPON`, `LSTA0`/`VCSTA0`), NBG0..3 cell tilemaps (4/8/16bpp, 1- and 2-word pattern names, `RAMCTL.CRMD` 15/24-bit CRAM), Window 0/1 + `LWTA0`/`LWTA1`, `PRINA`/`PRINB`/`PRISA` priorities, and VDP1 frame buffer |

The processor's code, the loops and the graph that a graphics chip runs come from the same instructions.

## What is not drawn as the chips do it

What `isa.satvdp` still leaves out:

- VDP1: Gouraud shading, mesh, half-transparency, shadow, end codes (`ECD`), 8-bit/pixel high-res/rotation frame buffer (`TVMR`), and double-buffered swap. A normal `4h` polygon command still fills its bounding box in the loop path. The erase takes the picture's size rather than `EWLR`/`EWRR`.
- VDP2: rotating backgrounds (`RBG0`/`RBG1`), colour calculation / alpha blending (`CCCTL`), shadow (`SDCTL`), sprite window, and `SPCTL` sprite types beyond RGB555 vs CRAM-indexed.

## Tests

`tests/isa/satvdp`: `satvdp_draw` and `satvdp_lines`, the VDP1's drawings on random commands. `tests/sys/saturn`:
`saturn_picture` and `saturn_graph`, the VDP2's picture on random states.
