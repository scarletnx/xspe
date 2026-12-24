<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/isa/vic2: the picture of MOS's VIC-II

The picture of MOS's VIC-II (package `:isa.vic2`), described as layers and sprites (`DEFLAYERS`,
`src/core/layers.lisp`). The machine is `src/sys/c64`; its registers, ports, raster interrupt and memory banks are there.

| File | Role |
|---|---|
| `files.cmake` | Area file list |
| `package.lisp` | `:isa.vic2` package and exports |
| `vic.lisp` | the window of cells or bitmap and the eight sprites, `vic2` |

## Tests

In `tests/sys/c64/tests.cmake`: `c64_picture` and `c64_graph`.
