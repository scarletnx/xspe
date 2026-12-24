<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/isa/townsvid: the picture of the board with two bitmaps and 1024 sprites

The picture of the board (package `:isa.townsvid`), described as layers and sprites (`DEFLAYERS`,
`src/core/layers.lisp`). The machine is `src/sys/towns`.

| File | Role |
|---|---|
| `files.cmake` | Area file list |
| `package.lisp` | `:isa.townsvid` package and exports |
| `screen.lisp` | `deflayers screen`: two bitmap layers and 1024 sprites |

## Tests

In `tests/sys/towns/tests.cmake`: `towns_picture` and `towns_graph`.
