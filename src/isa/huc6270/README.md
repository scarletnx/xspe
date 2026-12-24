<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/isa/huc6270: the picture of Hudson's HuC6270

The picture of Hudson's HuC6270 (package `:isa.huc6270`), described as layers and sprites (`DEFLAYERS`,
`src/core/layers.lisp`). The machines are `src/sys/pce` (one chip) and `src/sys/pcfx` (two); the chip's registers, ports and interrupts are there.

| File | Role |
|---|---|
| `files.cmake` | Area file list |
| `package.lisp` | `:isa.huc6270` package and exports |
| `vdc.lisp` | the two parts of one chip (a map of cells, 64 sprites), `vdc`: one chip before 512 colours, `vdc-pair`: two chips and their priorities |

The two chips of `vdc-pair` share their macros with `vdc`, the pce's one chip.

From the description come the instructions of a pixel (`defisa vdc`), the registers of a line and the search for the
line's sprites (`DEFINE-LAYER-ROWS`, `src/lib/layerrows.lisp`). The processor's code (`vdc-step`) and the graph that a
graphics chip runs come from the same instructions.

## Tests

In `tests/sys/pce/tests.cmake` and `tests/sys/pcfx/tests.cmake`: `NAME_picture` and `NAME_graph` of each.
