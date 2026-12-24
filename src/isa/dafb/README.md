<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/isa/dafb: the Quadra 800's picture

The 640 x 480 picture of the Quadra 800's DAFB and RAMDAC (package `:isa.dafb`), as instructions. The machine is
`src/sys/mac/quadra800`.

| File | Role |
|---|---|
| `files.cmake` | Area file list (`XSPE_DAFB`) |
| `package.lisp` | `:isa.dafb` package and exports |
| `pixel.lisp` | `defisa screen`: the dot's bytes, their rest in the next word, the colour, by depth |

## Tests

In `tests/isa/dafb/tests.cmake`: `dafb_pixel` and `lower_dafb_pixel`, the instructions and their graph against the text
that drew the picture before, on random states of every depth and stride, with each instruction left out in turn missed.
The machine's picture on random states is `tests/sys/mac/quadra800/picture.lisp`.
