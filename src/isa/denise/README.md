<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/isa/denise: the Amiga's bitplanes

The 320 x 256 picture of the Amiga's Denise in low resolution (package `:isa.denise`), as instructions. The machine is
`src/sys/amiga`; it fetches each line's bytes into the memory that the pixel reads.

| File | Role |
|---|---|
| `files.cmake` | Area file list (`XSPE_DENISE`) |
| `package.lisp` | `:isa.denise` package and exports |
| `pixel.lisp` | `defisa screen`: a bit of each of five planes, then the colour |

## Tests

In `tests/isa/denise/tests.cmake`: `denise_pixel` and `lower_denise_pixel`, the instructions and their graph against the
text that drew the picture before, on random states of every count of planes, with each instruction left out in turn
missed. The machine's picture on random states is `tests/sys/amiga/picture.lisp`.
