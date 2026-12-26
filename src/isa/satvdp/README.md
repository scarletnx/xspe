<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/isa/satvdp: what the Saturn's two video display processors draw

The drawing of the Saturn's VDP1 and VDP2 as instructions (package `:isa.satvdp`). The machine is `src/sys/saturn`: the
registers, the walk through the VDP1's command table and the interrupts are there.

| File | What it holds |
|---|---|
| `vdp1.lisp` | the VDP1's erase, polygon and sprite as programs at three rates: `VDP1-SETUP` once a rectangle, `VDP1-ROW` once a row, `VDP1-PIXEL` once a pixel. A word is a stage's number above the register or the words of the command that rule it |
| `loops.lisp`, `line.lisp` | the pixel's rules as loops over 64 pixels, which the kit's build writes out, and the drawing by them |
| `vdp2.lisp` | `deflayers vdp2`: the picture out of the back colour, the background NBG0 as a bitmap, and the VDP1's frame buffer |

The processor's code, the loops and the graph that a graphics chip runs come from the same instructions.

## What is not drawn as the chips do it

This says what the machine drew before the rules were instructions, no more and no less (`tests/isa/satvdp/before.lisp` is the
VDP1's old text). What it leaves out:

- VDP1: a polygon fills the rectangle around its four vertices, not the figure between them. No scaled or distorted
  sprite, polyline or line; no Gouraud shading, mesh, half transparency, shadow or flip; no end codes, no user clipping. A dot
  of 0 is always transparent. Every colour mode but the one of 32,768 colours is read as a byte a dot, and the number is added
  to the colour as a colour, with no colour bank and no lookup table. One frame buffer of 512 x 256 words: none of 8 bits, no second one.
- VDP1: the erase takes the picture's size, not the rectangle of EWLR and EWRR.
- VDP2: no rotating background, no cells, no scrolling, windows, priorities or colour calculation: only NBG0 as a bitmap of
  256 or 32,768 colours, unscrolled. The frame buffer is always in front; no sprite type (SPCTL) is looked at.

## Tests

`tests/isa/satvdp`: `satvdp_draw` and `satvdp_lines`, the VDP1's drawings on random commands. `tests/sys/saturn`:
`saturn_picture` and `saturn_graph`, the VDP2's picture on random states.
