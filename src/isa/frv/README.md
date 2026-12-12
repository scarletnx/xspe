# Fujitsu FR-V VLIW (`src/isa/frv`)

Package `ISA.FRV`: the 32-bit big-endian Fujitsu FR-V VLIW RISC / media architecture ([FRVARCH]), with all 743 canonical instruction encodings generated from GNU binutils 2.44's `opcodes/frv-desc.c` and `opcodes/frv-opc.c` ([BINUTILS]) by `tools/isagen/frv.lisp`.

## Coverage

All 743 canonical FR-V instruction encodings generated from GNU binutils 2.44 have full semantics (100% coverage):

* **Models** (`XSPE_FRV_MODEL`, default `frv`):
  * `frv`: 743 instructions — full FR-V architectural superset (integer, CC/carry, FR400 integer MAC, predicated conditional execution, single/dual-single/double IEEE 754 FPU, 40-bit media SIMD).
  * `fr550`, `fr500`, `fr400`: family subsets gated on CGEN `MACH_*` attributes.
* **State (`state.lisp`)**: 64 GPRs (`gr0` hardwired 0), 64 FPR/media registers (`fr0..fr63`), 64 coprocessor registers (`cpr0..cpr63`), 8 x 40-bit media accumulators (`acc0..acc7` with guard bytes `accg0..accg7`), `CCR` (`icc0..3` + `fcc0..3`), `CCCR` (`cr0..7`), `LR`, `LCR`, `IACC0H/L`, `PSR`, `TBR`, `BPSR`, `PCSR`, `FSR0`, `MSR0/1`, `GNER0/1`, `FNER0/1`.
* **VLIW execution (`exec.lisp`)**: fetches and executes 1-to-8-word VLIW packets terminated by bit 31 (`P=1`), with parallel branch-at-end-of-packet commitment.

## Regenerating encodings

Configure with `-DXSPE_REGEN=ON` and run:

```sh
cmake --build build --target frv-regen
ctest --test-dir build -R frv_regen
```

## Files

* `package.lisp`, `state.lisp`, `deffrv.lisp`: package, state struct, `defregs`/`defcontrol`/`defmem`/`defexceptions`, `deffrvenc`/`deffrv`.
* `model/{frv,fr550,fr500,fr400}.lisp`: FR-V core models.
* `gen/opcodes.lisp`: generated encoding table (`tools/isagen/frv.lisp`).
* `alu.lisp`, `mem.lisp`, `flow.lisp`, `fpu.lisp`, `media.lisp`: instruction semantics.
* `exec.lisp`, `enc.lisp`, `asm.lisp`, `cost.lisp`: VLIW packet executor/decoder/run loop, encoders, assembler, generic CPU cost model.
