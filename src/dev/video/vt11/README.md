<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/video/vt11` — DEC VT11 / VS60 Vector Display, QVSS (VCB01), and QDSS (VCB02)

Reusable DEC graphics peripheral suite (`:dev.video.vt11`) combining three DEC display controllers:

1. **VT11 / VS60 Vector Display Processor** (`vt11.lisp`):
   - 16-bit registers (`DPC`, `STATUS`, `XPOS`, `YPOS`, `NAME`, `REL`, `LPX`, `LPY`).
   - Display-list engine fetching 16-bit words from guest memory (`dev-dma-read8`): Character, Short Vector, Long Vector, Point, Graphplot X/Y, and Relative Point modes; `DJMP`, `DSTOP`/`DNOP`, Load Status A/B (intensity, blink, line type, light-pen enable, graphplot increment), and VS60 subroutine stack.
   - Emits rendered display primitives (vector, point, char) into a 256-entry inspection ring (`vt11-prim-count`, `vt11-take-prim`).
2. **VAXstation QVSS / VCB01 Monochrome Framebuffer** (`qvss.lisp`):
   - 1024x864 1-bpp monochrome framebuffer geometry, 16-register CRT controller (`CRT-ADDR`/`CRT-DATA`), 16x16 hardware cursor (`CUR-X`, `CUR-Y`, `CUR-PAT`), `CSR`, 3-button VSxxx-AA mouse state, LK201 keyboard RX/TX FIFO, and 60 Hz VSYNC interrupt.
3. **VAXstation QDSS / VCB02 8-Plane Color Framebuffer** (`qdss.lisp`):
   - 1024x864 8-plane Dragon/Adder/Viper register models: Adder timing & RasterOp controller (BitBLT/line/fill command completion), Viper 8-plane mask/ALU/foreground/background registers, Dragon 256-entry RGB color lookup table (`LUT`), and DMA template engine.

## References

- OpenSIMH (`[SIMH]`): `PDP11/pdp11_vt.c`, `display/vt11.c`, `VAX/vax_qvss.c`, `VAX/vax_qdss.c`.
- DEC *VT11 Graphic Display Processor Manual* (`[VT11]`), *VS60 Graphic Display System Manual* (`[VS60]`), *VCB01 Video Subsystem Technical Manual* (`[QVSS]`), *VCB02 Video Subsystem Technical Manual* (`[QDSS]`).

## Wiring

Instantiate with `make-vt11`, `make-qvss`, or `make-qdss`, reset with `*-reset`, map registers to `*-read` / `*-write`, advance display lists and VSYNC timers with `*-tick`, and query `*-irq-p`.
