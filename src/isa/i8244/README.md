<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/isa/i8244: the picture of Intel's 8244/8245

The picture of Intel's 8244/8245 (package `:isa.i8244`), described as layers and sprites (`DEFLAYERS`,
`src/core/layers.lisp`). The machine is `src/sys/odyssey2`; its registers, ports, font and sound are there.

| File | Role |
|---|---|
| `files.cmake` | Area file list |
| `package.lisp` | `:isa.i8244` package and exports |
| `vdc.lisp` | the grid, the sprites and the characters, `i8244` |

## Tests

In `tests/sys/odyssey2/tests.cmake`: `odyssey2_picture` and `odyssey2_graph`.
