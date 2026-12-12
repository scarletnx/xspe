# Tilera TILE-Gx / TILEPro VLIW (`src/isa/tile`)

Package `ISA.TILE`: the Tilera 64-bit TILE-Gx and 32-bit TILEPro 3-issue VLIW architectures ([TILEISA]), with all canonical instruction encodings generated from GNU binutils 2.44's `include/opcode/tile{gx,pro}.h` and `opcodes/tile{gx,pro}-opc.c` ([BINUTILS]) by `tools/isagen/tile.lisp`.

## Coverage

All canonical instruction encodings generated from GNU binutils 2.44 have full semantics (100% coverage) across both models (`XSPE_TILE_MODEL`, default `tilegx`):

* **`tilegx` (64-bit, default)**: all 313 canonical TILE-Gx instructions (549 per-pipe encodings across `tile-x0`, `tile-x1`, `tile-y0`, `tile-y1`, `tile-y2`, zero overlaps) — 64-bit and 32-bit (`*x`) scalar ALU, bitfields (`bfexts`/`bfextu`/`bfins`/`mm`), CRC-32 (`crc32_8`/`crc32_32`), 32x32->64 multiply/MAC, complex multiply (`cmul*`), loads/stores/post-add, atomics (`cmpexch*`, `exch*`, `fetchadd*`, `fetchand*`, `fetchor*`), branches/jumps, packed SIMD (`v1*` 8x8b, `v2*` 4x16b, `v4*` 2x32b), and hardware IEEE 754 FP assist (`fsingle_*`, `fdouble_*`).
* **`tilepro` (32-bit)**: all 208 canonical TILEPro instructions (403 per-pipe encodings across all 5 pipes with static-network `.sn` bit folded as `sn:1`, zero overlaps) — 32-bit scalar ALU, 16x16->32 multiply/MAC, 4x8b/2x16b SIMD, atomic `tns`, branches/jumps, and SPRs.
* **Parallel VLIW bundle execution (`exec.lisp`)**: fetches 64-bit little-endian bundles (`X`-mode 2-wide `X0||X1` or `Y`-mode 3-wide `Y0||Y1||Y2`), snapshots pre-bundle registers (`tile-r`) so every slot in a bundle reads pre-bundle state, and commits `tile-rnext` atomically at bundle end (enabling single-bundle register swaps).

## Regenerating encodings

Configure with `-DXSPE_REGEN=ON` and run:

```sh
cmake --build build --target tile-regen
ctest --test-dir build -R tile_
```

## Files

* `package.lisp`, `state.lisp`, `deftile.lisp`: package, state struct, 5 pipe `defisa`s sharing `tile`, `deftileenc`/`deftilegx`/`deftilepro`.
* `model/{tilegx,tilepro}.lisp`: TILE-Gx and TILEPro core models.
* `gen/{tilegx,tilepro}.lisp`: generated per-pipe encoding tables (`tools/isagen/tile.lisp`).
* `alu.lisp`, `mem.lisp`, `flow.lisp`, `simd.lisp`, `fp.lisp`, `pro.lisp`: instruction semantics.
* `exec.lisp`, `enc.lisp`, `asm.lisp`, `cost.lisp`: parallel bundle executor/decoders, per-pipe encoders, VLIW bundle assembler, generic CPU cost model.
