<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/isa/tegradc: a Tegra display controller's windows

The picture that the T210's display controller composes of its windows (package `:isa.tegradc`), as instructions: the
Switch in the lle mode (`src/sys/nx`).

| File | Role |
|---|---|
| `files.cmake` | Area file list (`XSPE_TEGRADC`) |
| `package.lisp` | `:isa.tegradc` package and exports |
| `pixel.lisp` | `defisa dcp`: the steps of a pixel, the words of a window's program (`dcp-window-insn`) |

A pixel begins with the background. Each window, from the back to the front, adds at most six instructions: whether it has the
pixel and which one of its source that is (scaled or not), the byte's column and the row in its surface (directions, columns
for lines), the byte in memory (pitch or block linear), its colour (three formats), and the blend (opaque, two kinds of
source-over, or the four factors that the registers choose). What the registers choose is in the words, so a graphics chip's
program has no branch for what a frame does not use; numbers are registers. The processor's code (`dcp-step`) and the
graph (`core::tegradc-dcp-nodes`) come from the same bodies.

`src/dev/soc/tegra/dcrows.lisp` makes a frame's program, registers and memory from the plan of `TDC-PREPARE`
(`src/dev/soc/tegra/dc.lisp`, which has the sources and what is *unverified*), and `src/sys/nx/bpmp/show.lisp` has the
graphics chip make the picture. It is the processor's, by `TDC-PIXEL`, on a host without a compute rasterizer and for windows
that the rows do not hold.

## Not described

- A surface that needs more than 4 MiB from the page of its first byte, a panel of more than 720 x 1280, an offset of
  more than 65535 bytes or 8191 lines, a start address that is no multiple of 4, and a pixel that does not lie at a multiple of its
  size: `tdc-rows-latch` gives 0.
- What `dc.lisp` does not model: the filters' taps, colour keys, YUV, the cursor.

## Tests

In `tests/isa/tegradc/tests.cmake`, in an lle build of the Switch:

- `tegradc_pixel`, `lower_tegradc_pixel`: the instructions and their graph against `TDC-PIXEL` on random windows written to
  the controller's registers, through `tdc-rows-latch`; each instruction left out in turn is missed; and what the rows refuse.
