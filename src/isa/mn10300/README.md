# Matsushita/Panasonic MN10300 / AM33 / AM33-2 (`src/isa/mn10300`)

Package: `ISA.MN10300`.

32-bit little-endian variable-length (1–7 byte) RISC/DSP architecture with
three models:

- `am33_2` (default): AM33-2 (MN103E + IEEE 754 single/double FPU, 821 canonical encodings).
- `am33`: AM33 (MN103E extended registers, MAC, 0xF7 parallel DSP, 677 canonical encodings).
- `mn10300`: base MN10300 / AM30 (`putx`/`getx`/`mulq`/`mulqu`/`sat16`/`sat24`/`bsch`, 231 canonical encodings).

## State

- Unified 16-entry 32-bit GPR bank `r[0..15]`: `r0..r7` = `e0..e7`, `r8..r11` = `a0..a3`, `r12..r15` = `d0..d3`.
- Control registers: `pc`, `npc`, `sp`, `usp`, `ssp`, `msp`, `epsw` (low 16 bits = `psw` with `Z/N/C/V` and AM33 `ZX/NX/CX/VX`), `mdr`, `mdrq`, `mcrh`, `mcrl`, `mcvf`, `lir`, `lar`, `fpcr`, `xr[0..15]`.
- AM33-2 FPU bank: 32 single-precision registers `fs0..fs31` (even/odd pairs form `fd0..fd30`).

## Encoding generation

`src/isa/mn10300/gen/opcodes.lisp` (834 canonical encodings across all three models) is
generated from GNU binutils `include/opcode/mn10300.h` and `opcodes/m10300-opc.c` by
[tools/isagen/mn10300.lisp](../../../tools/isagen/mn10300.lisp).

Regenerate and verify zero drift:

```sh
cmake -B build -DXSPE_REGEN=ON -DXSPE_ENABLE_TESTING=ON
ninja -C build mn10300-regen
ctest --test-dir build -R mn10300
```
