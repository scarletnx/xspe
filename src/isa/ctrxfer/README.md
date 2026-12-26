# src/isa/ctrxfer

The 3DS's memory fill, display transfer and texture copy engines, as far as they work on one unit: where it lies (linear or
in 8 x 8 tiles), its format, the 2x1 or 2x2 box filter. The commands, their registers and the guest's memory are
`src/sys/ctr/gpu.lisp`'s; a kit runs a transfer in lines of 64 (`loops.lisp`, `src/sys/ctr/gpuline.lisp`) when the source and
the output lie apart. The formats are the PICA's colour buffer formats (`src/isa/pica/format.lisp`, DEFTEXFMT), from which the
decoding and the encoding are made. `DEFINE-PIXEL-NODES` takes the same rules, for a card: it reads the source pixels at the
place `SRC` and gives them as `raw0`-`raw3`.

Tests: `ctr_gpu`, `lower_ctr_gpu_lines` (against the text before, `tests/sys/ctr/gpu_before.lisp`), `ctr_xfer_graph`.
