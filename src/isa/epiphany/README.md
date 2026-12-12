# Adapteva Epiphany (`src/isa/epiphany`)

Package: `ISA.EPIPHANY`.

32-bit little-endian RISC/FPU mesh-core architecture with mixed 16-bit and 32-bit
instructions (`epiphany32` model, 200 canonical encodings).

## State

- 64 unified 32-bit GPR / single-precision IEEE 754 FPU registers `r0..r63` (`r11`=`fp`, `r13`=`sp`, `r14`=`lr`).
- Four special-register banks (`movts`/`movfs`): core (`config`, `status`, `pc`, `iret`, `imask`, `ilat`, `ipend`, `ctimer0`/`1`, `fstatus`), DMA (`dma[0..15]`), memory (`memr[0..3]`), and mesh (`mesh[0..3]`).
- Dual condition-code sets in `status`: integer ALU (`AZ/AN/AC/AV/AVS`) and FPU/IALU2 (`BZ/BN/BV/BIS/BVS/BUS`); `config.TRM` selects rounding mode and `config.ARITHMODE` selects IEEE float vs signed int32 on `fadd`/`fsub`/`fmul`/`fmadd`/`fmsub`.

## Encoding generation

`src/isa/epiphany/gen/opcodes.lisp` (200 canonical non-alias encodings) is generated from
GNU binutils `opcodes/epiphany-desc.c` and `opcodes/epiphany-opc.c` by
[tools/isagen/epiphany.lisp](../../../tools/isagen/epiphany.lisp).

Regenerate and verify zero drift:

```sh
cmake -B build -DXSPE_REGEN=ON -DXSPE_ENABLE_TESTING=ON
ninja -C build epiphany-regen
ctest --test-dir build -R epiphany
```
