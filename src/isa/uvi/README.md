<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/isa/uvi: the picture of Signetics' 2637 UVI

The picture of Signetics' 2637 UVI (package `:isa.uvi`), described as layers and sprites (`DEFLAYERS`,
`src/core/layers.lisp`). The machine is `src/sys/arcadia`; its memory, ports, font, sound and what a sprite meets are there.

| File | Role |
|---|---|
| `files.cmake` | Area file list |
| `package.lisp` | `:isa.uvi` package and exports |
| `uvi.lisp` | the map of cells and the four sprites, `uvi` |

## Tests

In `tests/sys/arcadia/tests.cmake`: `arcadia_picture` and `arcadia_graph`.
