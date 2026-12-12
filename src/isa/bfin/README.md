# Analog Devices Blackfin (`src/isa/bfin`)

Package `ISA.BFIN`: the 16/32/64-bit Analog Devices Blackfin DSP/MCU architecture ([BFINPRM]), with instruction formats generated from GNU binutils 2.44's `include/opcode/bfin.h` and `opcodes/bfin-dis.c` ([BINUTILS]) by `tools/isagen/bfin.lisp`.

## Coverage

All 38 canonical Blackfin instruction formats (26 16-bit formats on `bfin16` and 12 32-bit formats on `bfin32`) generated from GNU binutils 2.44 have full semantics (100% coverage):

* **Models** (`XSPE_BFIN_MODEL`, default `bf533`): `bf533` (BF53x), `bf561` (dual-core BF56x), `bf609` (BF60x).
* **State (`state.lisp`)**: 8 data registers (`R0..R7`, 16-bit `.L`/`.H` halves), 8 pointer registers (`P0..P5`, `SP`, `FP`), 4 DAG register sets (`I0..I3`, `M0..M3`, `B0..B3`, `L0..L3`) with circular and FFT bit-reversed addressing, two 40-bit DSP accumulators (`A0`, `A1`), `ASTAT` status register, two zero-overhead hardware loops (`LC0/LT0/LB0`, `LC1/LT1/LB1`), return/system registers (`RETS`, `RETI`, `RETX`, `RETN`, `RETE`, `USP`, `SEQSTAT`, `SYSCFG`, `CYCLES/CYCLES2`, `EMUDAT`, `IMASK`).
* **Multi-issue execution (`exec.lisp`)**: executes 16-bit, 32-bit, and 64-bit parallel multi-issue packets (`M=1`: 32-bit DSP instruction plus two 16-bit load/store/DAG slots) and evaluates zero-overhead hardware loop bounds (`LB1/LC1/LT1` inner priority over `LB0/LC0/LT0`).
* **DSP & video (`dsp.lisp`)**: dual 16x16 fractional/integer/unsigned/mixed-mode MAC and multiply (`M_S2RND`, `M_T`, `M_W32`, `M_FU`, `M_TFU`, `M_IS`, `M_ISS2`, `M_IH`, `M_IU`), dual-16/32-bit saturating ALU, `SAA` 4-byte sum-of-absolute-differences, `BYTEOP1P`/`BYTEOP16P`/`BYTEOP16M`/`BYTEOP2P`/`BYTEOP3P`/`BYTEPACK`/`BYTEUNPACK`, `VIT_MAX`, `SIGNBITS`, `ONES`, `EXPADJ`, `EXTRACT`/`DEPOSIT`, `BXOR`/`BXORSHIFT`, `ALIGN8`/`16`/`24`, and `DIVS`/`DIVQ` hardware division (`alu.lisp`).

## Regenerating encodings

Configure with `-DXSPE_REGEN=ON` and run:

```sh
cmake --build build --target bfin-regen
ctest --test-dir build -R bfin_regen
```

## Files

* `package.lisp`, `state.lisp`, `defbfin.lisp`: package, state struct, `defregs`/`defcontrol`/`defmem`/`defexceptions` on `bfin16` and `bfin32`, `defbfinenc`/`defbfin16`/`defbfin32`.
* `model/{bf533,bf561,bf609}.lisp`: Blackfin family core models.
* `gen/opcodes.lisp`: generated format table (`tools/isagen/bfin.lisp`).
* `ctrl.lisp`, `alu.lisp`, `mem.lisp`, `dsp.lisp`: instruction semantics.
* `exec.lisp`, `enc.lisp`, `asm.lisp`, `cost.lisp`: guest executor/decoder/step/run loop, run-time encoders, compile-time assembler with parallel packets, generic CPU cost model.
