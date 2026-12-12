# src/isa/amd29k: the AMD Am29000 / Am29050 RISC family

Package `ISA.AMD29K`. One declarative description of the AMD 29000 RISC family
(Am29000 and Am29050) [BINUTILS215]. Each CPU model is a `defmodel`
(`model/<name>.lisp`) and its own 32-bit big-endian ISA sharing one state struct
(`a29k-cpu`). The build loads the models listed in `XSPE_AMD29K_MODELS`
(`am29000` and `am29050` by default).

| Model | CPU | Encodings | Highlights |
|---|---|---|---|
| `am29000` | AMD Am29000 (+ Am29027 FPU) | 185 | 128 globals (`gr0` indirect via `IPA`/`IPB`/`IPC`, `gr1` sliding local stack-cache pointer), 128 locals (`lr0..lr127`), delayed branches, step mul/div, IEEE 754 FPU |
| `am29050` | AMD Am29050 | 200 | Adds `consthz`, `orn`/`orn.i`, `iretinv`, `multm`/`multmu`, `sqrt`, `class`, `fdmul`, 4 FP accumulators (`fmac`/`dmac`, `fmsm`/`dmsm`, `mfacc`/`mtacc`) |

## Files

| File | Contents |
|---|---|
| `package.lisp`, `model.lisp`, `model/*.lisp` | Package exports, model family and `am29000` / `am29050` models |
| `state.lisp` | `a29k-cpu` (`gr`, `lr`, `sr`, `acc`, `tlb`, `mem`, `pc`, `npc`, delay-slot state), sliding stack-cache register indexing via `gr1`, indirect `IPA`/`IPB`/`IPC` dereferencing, ALU status (`BP`/`FC`/`C`/`Z`/`N`/`V`/`DF`), big-endian memory |
| `defa29k.lisp`, `gen/opcodes.lisp` | Encoding registry (`gen/opcodes.lisp` generated from GNU binutils 2.15 `include/opcode/a29k.h` by `tools/isagen/amd29k.lisp`) and `defa29k` |
| `alu.lisp` | Constants (`const`/`consth`/`consthz`/`constn`), add/sub/carry/reverse-sub/overflow-trapping variants, bitwise logic, shifts, `clz`, `extract`, byte/halfword extract & insert (`exbyte`/`inbyte`/`exhw`/`exhws`/`inhw`/`cpbyte`), boolean comparisons (`#x80000000` true), step and full multiply/divide |
| `mem.lisp` | `load`/`loadl`/`loadm`/`loadset`/`store`/`storel`/`storem`, special-purpose registers (`mfsr`/`mtsr`/`mtsrim`), `setip`, and TLB (`mftlb`/`mttlb`/`inv`) |
| `flow.lisp` | Delayed branches (`jmp`/`jmpt`/`jmpf`/`jmpfdec`/`call` and indirect/absolute forms), assert traps (`as*`), `emulate`, `iret`/`iretinv`, `halt` |
| `fpu.lisp` | Single/double IEEE 754 arithmetic, comparisons, `convert`, and Am29050 `sqrt`/`class`/`fdmul`/`fmac`/`dmac`/`fmsm`/`dmsm`/`mfacc`/`mtacc` via `src/core/float.lisp` |
| `exec.lisp`, `enc.lisp`, `asm.lisp` | Per-model executors, decoders, delayed-branch `step` and `run`, encoder, loader and two-pass test assembler |

## Regenerating encodings

Build with `-DXSPE_REGEN=ON` and run the target `amd29k-regen` to regenerate
`gen/opcodes.lisp` from GNU binutils 2.15 `include/opcode/a29k.h`.
