<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/isa/wmsvideo: the Williams 6809 board's picture

The 304 x 256 picture of the Williams arcade board (package `:isa.wmsvideo`), as instructions. The machine is
`src/sys/williams`.

| File | Role |
|---|---|
| `files.cmake` | Area file list (`XSPE_WMSVIDEO`) |
| `package.lisp` | `:isa.wmsvideo` package and exports |
| `pixel.lisp` | `defisa screen`: the column's byte, the palette byte of its four bits, the colour |

## Tests

In `tests/isa/wmsvideo/tests.cmake`: `wmsvideo_pixel` and `lower_wmsvideo_pixel`, the instructions and their graph against
the text that drew the picture before, on random states, with each instruction left out in turn missed. The machine's
picture on random states is `tests/sys/williams/picture.lisp`.
