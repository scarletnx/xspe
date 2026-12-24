<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/isa/dkongvid: the picture of the TKG4 board

The picture of the TKG4 board (package `:isa.dkongvid`), described as layers and sprites (`DEFLAYERS`,
`src/core/layers.lisp`). The machine is `src/sys/dkong`.

| File | Role |
|---|---|
| `files.cmake` | Area file list |
| `package.lisp` | `:isa.dkongvid` package and exports |
| `screen.lisp` | `deflayers screen`: a map of cells and 128 sprites |

## Tests

In `tests/sys/dkong/tests.cmake`: `dkong_picture` and `dkong_graph`.
