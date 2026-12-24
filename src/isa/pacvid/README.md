<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/isa/pacvid: the picture of the 224 x 288 Z80 board

The picture of the 224 x 288 Z80 arcade board (package `:isa.pacvid`), described as layers and sprites (`DEFLAYERS`,
`src/core/layers.lisp`). The machine is `src/sys/pacman`.

| File | Role |
|---|---|
| `files.cmake` | Area file list |
| `package.lisp` | `:isa.pacvid` package and exports |
| `screen.lisp` | `deflayers screen`: 28 x 36 cells in the board's order and 8 sprites |

## Tests

In `tests/sys/pacman/tests.cmake`: `pacman_picture` and `pacman_graph`.
