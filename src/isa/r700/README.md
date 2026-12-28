<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/isa/r700: AMD R700 (TeraScale)

Package `ISA.R700`. The shader ISA of AMD's R700 family, which the Wii U's GPU (Latte) is derived from: a
control-flow program (CF) whose instructions start clauses of ALU instructions (VLIW5: up to five scalar
operations a group, X Y Z W and Trans), of vertex and texture fetches and of memory reads, and export
the results [R700ISA]. A guest of the machine that will use it (`src/sys/wiiu`); its tests load it in
every build (docs/isa.md).

Its formats and opcodes are not written by hand: `tools/isagen/r700.lisp` (Lisp, run by ctil only with `-DXSPE_REGEN=ON`)
reads chapter 10, "Microcode Formats", of AMD's *R700-Family Instruction Set Architecture*, Revision 1.0a
[R700ISA] (pinned in `cpmfile.json` as `amd-r700-isa`, SHA-512; AMD's own TechDocs link answers with no
file, X.Org keeps the guide), and writes `gen/enc.lisp`, which is committed: the 28 doublewords of the
CF, ALU, vertex-fetch, texture-fetch, memory-read and data-share formats with their fields, and every
value the guide enumerates for a field, with its description.

| File | What |
|---|---|
| `defr700.lisp` | `defr7format`, `defr7enum`, their registry, `r700-field`, `r700-opcodes` (the values of the instruction fields) |
| `gen/enc.lisp` | 28 formats, 201 fields, 460 values: 227 opcodes (CF 26, ALU clause 7, alloc and export 10, ALU OP2 115, OP3 22, vertex fetch 3, texture fetch 29, memory 15) and the other fields' values (generated) |
| `decode.lisp` | `r700-cf-kind`, `r700-cf-op`, `r700-alu-op3-p`, `r700-alu-op`, `r700-fetch-op`, `r700-say-op` |
| `state.lisp` | Data-Oriented R700 shader thread state (`r700`): GPRs `R0..R127` (with clause temporaries `R124..R127`), `PV.xyzw`/`PS`, `AR.xyzw`, `aL`, `C0..C255`, KCache `KC0`/`KC1` banks, bool and DX9 loop constants, 1-bit valid and 2-bit per-pixel active state, 64-entry CF stack, exports (`POS`/`PARAM`/`PIX`/`Z`), scratch, LDS, vertex/texture descriptors, general shader memory, and explicit refusal diagnostics |
| `asm.lisp` | Declarative field packers driven by `gen/enc.lisp` (`r700-word`, `r700-enum-val`, `r700-enc-*`, `r700-put-*`) |
| `alu.lisp` | 32-bit and 64-bit (double-precision) ALU OP2 & OP3 semantics (IEEE 754 via `src/core/float.lisp` and transcendentals via `src/core/shade.lisp`), DX9 vs IEEE multiply/NaN rules, input/output modifiers (`ABS`, `NEG`, `OMOD`, `CLAMP`), 4-slot reductions (`DOT4`, `DOT4_IEEE`, `CUBE`, `MAX4`), 2-slot and 4-slot 64-bit FP operations (`ADD_64`, `MUL_64`, `MULADD_64*`, `FLT32_TO_FLT64`, `FLT64_TO_FLT32`, `FREXP_64`, `LDEXP_64`, `FRACT_64`, `PRED_SET*_64`), VLIW5 parallel slot assignment and simultaneous read-before-write execution, trailing literals, `PV`/`PS`, `MOVA*`, `PRED_SET*`, `KILL*`, and ALU clause runner |
| `fetch.lisp` | Vertex fetch (`VTX_INST_FETCH`, `VTX_INST_SEMANTIC`, common 8/16/32-bit formats and endian swaps), memory reads (`MEM_OP_RD_*`) and Local Data Share (`MEM_OP_LOCAL_DS_{WRITE,READ}`), and texture fetch (`TEX_INST_SAMPLE*`, `TEX_INST_LD`, `TEX_INST_GET_TEXTURE_RESINFO`, `TEX_INST_GET_NUMBER_OF_SAMPLES`, `TEX_INST_GET_COMP_TEX_LOD`, `TEX_INST_GET_LERP`, `TEX_INST_KEEP_GRADIENTS`, gradients) via `notinline` hooks (`r700-tex-sample`, `r700-mem-read`, `r700-mem-write`) |
| `cf.lisp` | CF condition tests, branch/loop/call stack, exports (`EXPORT`, `EXPORT_DONE`, `MEM_*`), `r700-step`, and `r700-run` |
| `format.lisp` | Declarative `core:deftexfmt` surface, colour, depth, and BC1..BC5 texture formats (`#x1E000..#x1E033`) and R600/Latte 1D/2D/2B surface tiling (`r700-tile-offset`) |

Regenerate: `cmake -S . -B build -DXSPE_REGEN=ON && cmake --build build --target r700-regen`; the test
`r700_regen` (REGEN mode) requires an identical file. The generator checks every format: fields that overlap or
pass bit 31 stop it, and the bits no field has are printed as reserved in `enc.lisp`.

## Checked against Mesa

`r700_mesa` (REGEN mode) looks up every ALU, CF and fetch operation that Mesa's r600 driver gives an R700
opcode [MESAR600] by its value in the generated table. Of its 222, 218 are values the guide has; the
report, held by `tests/golden/r700_mesa.out`, lists where the two name one value differently (Mesa's
VFETCH is the guide's VTX_INST_FETCH, its RET CF_INST_RETURN, its CF_NATIVE pseudo-operation the value of
CF_INST_NOP, ...) and the four CF_INST values Mesa has that the guide prints as reserved: 25, 27, 28 and
29 (END_PROGRAM, TEX_ACK, VTX_ACK, VTX_TC_ACK). The CF executor accepts those four Mesa/Latte CF values
alongside the 26 table opcodes, while `decode.lisp` keeps the table exact.

## Errata

Mended in `tools/isagen/r700.lisp` and in `alu.lisp`, each found by reading the guide against Mesa's r600
backend [MESAR600].

| # | Where | The guide says | Hardware / Mesa |
|---|---|---|---|
| R-1 | `ALU_WORD1_OP3`, `ALU_INST` 29 | `OP3_INST_CMNDGT_INT` | `OP3_INST_CNDGT_INT`, as chapter 4's table (4.4) names it |
| R-2 | Ch. 9 `SUB_INT` | `dst = src1 - src0` | `dst = src0 - src1` (`sfn_instr_alu.cpp`) |
| R-3 | Ch. 9 `LSHR_INT` / `SQRT_IEEE` | `src0 << src1` / `ApproximateRecipSqrt` | unsigned shift right / square root |
| R-4 | Ch. 9 `SIN` / `COS` | domain `[-PI, +PI]` (R600 text) | R700 takes normalised turns `[-0.5, +0.5]`, computing `sin(2*pi*x)` / `cos(2*pi*x)` (`sfn_nir_lower_alu.cpp`) |
| R-5 | Ch. 9 `LDEXP_64` | p. 9-77 prose puts double in `src1` and exponent in `src0` | `src0` holds the 64-bit float (`even` MSW, `odd` LSW) and `src1` holds the signed 32-bit exponent (matches p. 9-78 example and input-modifier rules) |

The OP2 ALU_INST field is printed again on two later pages as [17:8], enum(10); its first row's [17:7],
enum(11) is kept (`enc.lisp` says so), as the field's description says its top three bits must be zero.

## Not done yet, and the seams

* Filtered / mipmapped / shadow / cubemap texture sampling beyond the default `notinline` nearest-RGBA32F
  `r700-tex-sample` hook, and 2x2 pixel-quad lockstep derivatives (`GET_GRADIENTS_*` / `KEEP_GRADIENTS`
  from neighbouring lanes).
* The command processor that feeds it (PM4 type-3 packets and the R6xx/R7xx register spaces): a model
  of `src/isa/pm4`, to come.
