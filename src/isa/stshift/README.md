<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/isa/stshift: the Atari ST's picture

The 640 x 400 picture of the Atari ST's Shifter (package `:isa.stshift`), as instructions. The machine is `src/sys/st`.

| File | Role |
|---|---|
| `files.cmake` | Area file list (`XSPE_STSHIFT`) |
| `package.lisp` | `:isa.stshift` package and exports |
| `pixel.lisp` | `defisa screen`: a bit of each plane, then the colour, for low, medium and high |

## Tests

In `tests/isa/stshift/tests.cmake`: `stshift_pixel` and `lower_stshift_pixel`, the instructions and their graph against
the text that drew the picture before, on random states of every mode, with each instruction left out in turn missed.
The machine's picture on random states is `tests/sys/st/picture.lisp`.
