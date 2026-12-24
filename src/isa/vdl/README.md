<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/isa/vdl: a line of the 3DO's picture

A dot of a line of the 3DO's 320 x 240 picture (package `:isa.vdl`), as instructions. The display list, which says what
each line is and loads the colour table, is walked by the machine, `src/sys/threedo`.

| File | Role |
|---|---|
| `files.cmake` | Area file list (`XSPE_VDL`) |
| `package.lisp` | `:isa.vdl` package and exports |
| `pixel.lisp` | `defisa screen`: the dot out of its word, its channels through the table, by the line's kind |

## Tests

In `tests/isa/vdl/tests.cmake`: `vdl_pixel` and `lower_vdl_pixel`, the instructions and their graph against the text that
drew the picture before, on random states of every kind of line, with each instruction left out in turn missed. The
machine's picture on random display lists is `tests/sys/threedo/picture.lisp`.
