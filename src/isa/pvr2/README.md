# pvr2: how the PowerVR2 (CLX2) draws a triangle

The Dreamcast's graphics chip, from the moment when it has a whole triangle to the frame buffer in video memory. The tile
accelerator's packets, which triangles are made of, are read by the machine (`src/sys/dreamcast/pvr.lisp`).

| File | What it holds |
|---|---|
| `state.lisp` | the triangle, the registers that rule a stage, and what is worked out once a triangle, once a row, once a pixel |
| `pixel.lisp` | a pixel's rules (`pv-pixel`): one instruction a stage, its word a stage's number above the register or the parameter word that rules it |
| `prim.lisp` | a triangle's set-up (`pv-setup`) and its rows (`pv-row`), the lists of words that a triangle runs (its programs), and `PV-TRIANGLE`; what a scene begins with (`PV-BACKGROUND`, `PV-FILL`); one texel alone, of the largest level or of a smaller one |
| `loops.lisp`, `line.lisp` | the pixel's rules as loops over 64 pixels, which the kit's build writes out, and what may be drawn so |

A program has only the stages that a triangle needs: one without a texture has none of the texture's, an opaque one does not
read the frame buffer.

## What is not drawn as the chip does it

This says what the machine drew before the rules were instructions, no more and no less (`tests/isa/pvr2/before.lisp` is
that text, and the tests compare the two). What it leaves out of the chip:

- the plane behind the scene has one colour, its first vertex's, and neither a texture nor a depth of its own;
- the culling mode of the ISP word (bits 28 and 27);
- the user tile clip, which the tile accelerator's packets set;
- fog, in all its modes;
- filters: a texel is always the nearest one;
- the second accumulation buffer (the TSP word's source and destination select);
- the frame buffer's packing: 0, 1 and 2 are all written as RGB 565, and 3 to 7 all as 32 bits;
- an ISP word of 0 stands for "greater or equal" with depth writes on.

Sources: [KOS-PVR] for the parameter words and the registers, [MAME-PVR2] for the twiddled order, the palette's banks and
the smaller levels' places (`docs/refs.md`).
