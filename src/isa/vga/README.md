<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/isa/vga: the standard VGA's picture

What a standard VGA with the Bochs VBE shows (package `:isa.vga`), as instructions: at most 2560 x 1600. The device is
`src/dev/video/vga`, whose `draw.lisp` reads the registers into each line's.

| File | Role |
|---|---|
| `files.cmake` | Area file list (`XSPE_VGA`) |
| `package.lisp` | `:isa.vga` package and exports |
| `pixel.lisp` | `defisa screen`: the dot, its cell or bytes, the glyph or the rest of the bytes, the colour, by the line's kind |

## Tests

In `tests/dev/video/vga`: `vga_picture`, hashes of random states whose golden the text before the instructions made,
`vga_graph` and `lower_vga_graph`, the graph that a graphics chip runs against the processor's picture, and `dev_vga`.
