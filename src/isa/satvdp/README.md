<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/isa/satvdp: what the Saturn's two video display processors draw

The drawing of the Saturn's VDP1 and VDP2 as instructions (package `:isa.satvdp`). The machine is `src/sys/saturn`: the
registers, the walk through the VDP1's command table and the interrupts are there.

| File | What it holds |
|---|---|
| `vdp1.lisp` | the VDP1's erase (`EWLR`/`EWRR`), polygon, normal/scaled/distorted sprites, polylines and lines: `VDP1-SETUP`/`VDP1-ROW`/`VDP1-PIXEL` programs for rectangle fills and normal sprites across all 6 colour modes (`CM=0..5`), plus shared texel/clipping/quad rasterizers (`1h`..`7h`) with 8bpp/16bpp `TVMR` frame buffers, Gouraud shading (`CMDGRDA`), mesh, half-luminance, half-transparency, shadow, `MON`, and end codes (`ECD`) |
| `loops.lisp`, `line.lisp` | the pixel's rules as loops over 64 pixels, which the kit's build writes out, and the drawing by them |
| `vdp2.lisp` | `deflayers vdp2`: back colour (`BKTAU.BKCLMD` per-line table), line colour screen (`LNCLEN`/`LCTAU`/`LCTAL`), mosaic (`MZCTL`, NBG0..3 with VCS override and RBG0/1 horizontal-only), NBG0/1 bitmaps (256/32768/16.77M `XBGR8888`, `N0BMSZ`/`N1BMSZ`, `TPON`, `LSTA0`/`VCSTA0`), NBG0..3 cell tilemaps (4/8/16bpp, 1- and 2-word pattern names, `PLSZ`, `RAMCTL.CRMD` 15/24-bit CRAM), `RBG0` and `RBG1` rotation backgrounds (96-byte RPA/RPB affine parameter tables, `RPMD 0..3` incl. coefficient switch and `WCTLD[7:0]` Rotation Parameter Window, `KTCTL`/`KTAOF` 1- and 2-word coefficient tables with `TP` and `KMD 0..3`, 16-plane cell maps and `RBG0` 512x256/512x512 bitmaps, `OVR` 0..3 with `OVPNRA/B`), Colour Calculation (`CCCTL`, `EXCCEN` 3-/4-layer blending, `BOKEN`/`BOKN` horizontal 1:1:2 gradation, `CCRSA..CCRLB`, `SPCTL.SPCCCS`/`SPCCN`, ratio and additive), per-layer Colour Offset (`CLOFEN`/`CLOFSL`/`COAR..COBB`), Shadow (`SDCTL`: normal shadow, transparent MSB shadow `TPSDSL`, MSB self-shadow), Windows 0/1 + `LWTA0`/`LWTA1` + Sprite Window (`WCTLA..WCTLD`), `PRINA`/`PRINB`/`PRIR`/`PRISA..PRISD` priorities, and VDP1 frame buffer (`SPCTL` Types `0..15`, `SPCLMD`, `SPWINEN`, `CRAOFB.SPCAOS`) |

The processor's code, the loops and the graph that a graphics chip runs come from the same instructions.

## What is not drawn as the chips do it

What `isa.satvdp` still leaves out:

- VDP1: a normal `4h` polygon command still fills its bounding box in the loop path.

## Tests

`tests/isa/satvdp`: `satvdp_draw` and `satvdp_lines`, the VDP1's drawings on random commands. `tests/sys/saturn`:
`saturn_picture` and `saturn_graph`, the VDP2's picture on random states.
