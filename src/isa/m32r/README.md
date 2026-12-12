# Mitsubishi/Renesas M32R (`src/isa/m32r`)

The 32-bit Mitsubishi/Renesas M32R / M32RX / M32R2 RISC + DSP architecture (package `ISA.M32R`), with canonical 16-bit and 32-bit big-endian encodings generated from GNU binutils 2.44's `opcodes/m32r-{opc.h,opc.c,desc.c}` ([BINUTILS]) by `tools/isagen/m32r.lisp`.

## Coverage

All 148 canonical instruction encodings generated from GNU binutils have complete declarative semantics (100% coverage):

* **Models** (`XSPE_M32R_MODEL`, default `m32r2`):
  * `m32r2`: 133 instructions — complete M32R2 core (base M32R + M32RX dual-accumulator DSP, parallel 16+16 packets, conditional calls/jumps/skips, saturating ALU, `pcmpbz` + M32R2 byte/halfword `div*`/`rem*`).
  * `m32rx`: 126 instructions — M32RX core (base M32R + dual-accumulator `a0`/`a1` DSP, parallel 16+16 packets, `divh`, `bcl`/`bncl`, `jc`/`jnc`, `sc`/`snc`, `cmpeq`/`cmpz`, `sat`/`satb`/`sath`, `pcmpbz`, `sth-plus`/`stb-plus`).
  * `m32r`: 104 instructions — base M32R core (single 56-bit accumulator `a0` with implicit-`a0` DSP encodings `machi`..`rach`).
* **State (`state.lisp`)**: 16 GPRs (`r0..r15`, with `r15` banked between `SPI` and `SPU` by `PSW.SM`), control registers (`PSW`, `CBR`, `SPI`, `SPU`, `EVB`, `BPC`, `BBPSW`, `BBPC`), 56-bit signed DSP accumulators `a0` and `a1`, atomic `lock` flag, and big-endian 32-bit flat memory.
* **Parallel packets (`exec.lisp`)**: executes 4-byte aligned 32-bit instructions (bit 31 = 1), sequential 16-bit instructions, and parallel 16+16 packets (right halfword bit 15 = 1) with pre-packet input snapshot semantics.

## Regenerating encodings

Configure with `-DXSPE_REGEN=ON` and run:

```sh
cmake --build build --target m32r-regen
ctest --test-dir build -R m32r_regen
```

## Files

* `package.lisp`, `state.lisp`, `defm32r.lisp`: package, state struct, `defregs`/`defcontrol`/`defmem`/`defexceptions`, `defm32renc`/`defm32r`.
* `model/{m32r2,m32rx,m32r}.lisp`: M32R core model definitions.
* `gen/opcodes.lisp`: generated encoding table (`tools/isagen/m32r.lisp`).
* `alu.lisp`, `dsp.lisp`, `mem.lisp`, `flow.lisp`: instruction semantics.
* `exec.lisp`, `enc.lisp`, `asm.lisp`, `cost.lisp`: unified 32-bit decoder, parallel packet executor, run-time encoders, compile-time assembler with `:par` and binutils aliases, generic CPU cost model.
