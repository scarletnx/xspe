<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/isa/galaxvid: the picture of the board with a star field

The picture of the Z80 arcade board with a star field (package `:isa.galaxvid`), described as layers and sprites
(`DEFLAYERS`, `src/core/layers.lisp`). The machine is `src/sys/galaxian`; its shift register of the stars is there.

| File | Role |
|---|---|
| `files.cmake` | Area file list |
| `package.lisp` | `:isa.galaxvid` package and exports |
| `screen.lisp` | `deflayers screen`: a map with a scroll a column, sprites, bullets and the star field |

## Tests

In `tests/sys/galaxian/tests.cmake`: `galaxian_picture` and `galaxian_graph`.
