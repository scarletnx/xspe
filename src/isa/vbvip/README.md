<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/isa/vbvip: what the VB's video processor draws

The drawing into the frame buffers (package `:isa.vbvip`) as instructions (`DEFISA`): a primitive is one eye's window of
a world, or one eye's 8 x 8 cell of an object. The set-up runs once a primitive, the row once a line, the pixel's rules
for each dot. Which worlds and objects are drawn, and in what order, is the machine's walk (`src/sys/vb/vip.lisp`).

| File | Role |
|---|---|
| `files.cmake` | Area file list |
| `package.lisp` | `:isa.vbvip` package and exports |
| `pixel.lisp` | the registers and the pixel's instructions |
| `prim.lisp` | a primitive's set-up and a line's, as instructions |
| `draw.lisp` | a window drawn a line and a pixel at a time; the walk of one range of objects |
| `loops.lisp` | the pixel's instructions as loops over a line of pixels, written out by the kit's build |
| `line.lisp` | a line in runs of 64 pixels, for a machine whose build wrote the loops |

## Tests

In `tests/isa/vbvip/tests.cmake`: `vbvip_draw` (against the drawing by hand, random worlds and objects) and
`vbvip_lines` (the same through the loops).
