<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/isa/antic: a line of the Atari 800's picture

A dot of a line of ANTIC and GTIA's 320 x 192 picture (package `:isa.antic`), as instructions. The display list, which says
what each line is, is walked by the machine, `src/sys/atari800`.

| File | Role |
|---|---|
| `files.cmake` | Area file list (`XSPE_ANTIC`) |
| `package.lisp` | `:isa.antic` package and exports |
| `pixel.lisp` | `defisa screen`: the column's byte, the glyph's, the colour register, GTIA's colour, by the line's kind |

## Tests

In `tests/isa/antic/tests.cmake`: `antic_pixel` and `lower_antic_pixel`, the instructions and their graph against the text
that drew the picture before, on random states of every kind of line, with each instruction left out in turn missed. The
machine's picture on random display lists is `tests/sys/atari800/picture.lisp`.
