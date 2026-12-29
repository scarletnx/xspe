<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/isa/scanout: a frame buffer in memory

The picture of a machine whose display controller reads finished pixels out of memory (package `:isa.scanout`), as
instructions: the N-Gage (`src/sys/ngage`), the Zeebo (`src/sys/zeebo`), iOS (`src/sys/ios`, `src/os/darwin`) and the Dreamcast
(`src/sys/dreamcast`).

| File | Role |
|---|---|
| `files.cmake` | Area file list (`XSPE_SCANOUT`) |
| `package.lisp` | `:isa.scanout` package and exports |
| `pixel.lisp` | `defisa scan`: eight instructions, the program that a picture's format gives |

A pixel is a function of its place in the line, where the line starts (`start`, counted from the picture's first pixel) and the
memory from that pixel on, in two steps, each an instruction: its bits (a word, half of one, or three bytes that may lie in two) and their colour (one
instruction a format, and one for a controller that is off, which shows the border's colour). The processor's code (`scan-step`) and the graph that a graphics chip runs come from
the same bodies.

A machine gives where its picture lies, its size and stride, and which of these formats its controller's number means, with
`define-fb-picture` (`src/dev/video/fbpicture`).

## Not described

- Pixels of 32 bits with red the lowest or with the unused byte the lowest, and memories whose upper half comes first: no
  machine that uses this has them yet. The Xbox 360, the Wii U and Android do.
- A picture of more than 1,048,576 words, its lines counted by the stride. What a
  chip shows for the lines past them is not known; here they are black.

## Tests

In `tests/isa/scanout/tests.cmake`:

- `scanout_pixel`, `lower_scanout_pixel`: the instructions and their graph against the text that drew the N-Gage's picture
  before (and what the Dreamcast's did, for the two formats of its own and the border), on random memories, in each format and with the
  controller off; each instruction left out in turn is missed.
