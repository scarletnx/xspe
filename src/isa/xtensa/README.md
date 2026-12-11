# src/isa/xtensa: the Cadence Tensilica Xtensa ISA

One description of the Xtensa ISA (package `ISA.XTENSA`), from the manual [XTISA] (RC-2010.1). The role is a guest.
There is no machine and no pair yet. The facts that the manual leaves to an implementation come from QEMU's
`target/xtensa` [QEMUXT], read as facts. `docs/refs.md` gives the keys.

## Configurations

An Xtensa processor is a configuration: the core and a set of options. Each configuration is a model
(`model/<name>.lisp`, a core `defmodel`). A build has one model (`XSPE_XTENSA_MODEL`, default `de233`), so each
option is a constant of the generated code. The options are the model's `:features`. The options that are
configured but not described are its `:undescribed`.

| Model | From [QEMUXT] | Byte order | ARs | Options not in the others |
| --- | --- | --- | --- | --- |
| `de233` | `de233_fpu` (LX7) | little | 32 | single- and double-precision FP (`:fp`, `:dfp`) |
| `kc705be` | `test_kc705_be` | big | 32 | MUL32 high |
| `lx106` | `lx106` (the ESP8266's) | little | 16 | no windows, no loops, no MAC16, no Boolean |

## What is described

| File | Contents |
| --- | --- |
| `state.lisp` | The state, the register files, control flow (2- or 3-byte instructions), the exceptions, memory, the window. |
| `defxt.lisp` | `DEFXT`: an encoding in the manual's formats (7.1), in the configuration's byte order. |
| `alu.lisp` | ADD to SUBX8, logic, MOVI, the SAR shifts, EXTUI, the Code Density ALU, NSA, MinMax, SEXT, CLAMPS, the conditional moves, MUL16, MUL32, MUL32 high, DIV32, the Boolean Option. |
| `ldst.lisp` | The loads and stores, L32R, L32I.N, S32I.N, L32AI, S32RI, S32C1I, L32E, S32E. |
| `flow.lisp` | The branches, J, JX, CALL0, CALLX0, RET, the Loop Option, CALLn, CALLXn, ENTRY, RETW, MOVSP, ROTW. |
| `mac16.lisp` | The MAC16 Option: UMUL, MUL, MULA, MULS of the AA, AD, DA, DD forms, the LDINC and LDDEC forms. |
| `sys.lisp` | RSR, WSR and XSR of each special register, the barriers, ILL, SYSCALL, RFE, RFDE, RFWO, RFWU, RFI, RSIL, WAITI, debug, external registers, thread pointer, TLB, cache. |
| `fp.lisp` | Single- and double-precision Floating-Point Coprocessor (`:fp`, `:dfp` DFPU): FCR/FSR, loads/stores, arithmetic, FMA, conversions, comparisons, conditional moves, and div/sqrt helpers. |
| `exec.lisp` | The executor and decoder, the fetch and the length, the step with the loop-back, the delivery of exceptions (XEA2) and window exceptions, the interrupts, run, start, reset. |
| `asm.lisp` | An assembler from the `DEFXT` encodings and their `:asm` operands, for the tests. |

### Byte order

The 24-bit word is read in the configuration's byte order. The big-endian word is the little-endian word's units
in the reverse order. Each unit keeps the order of its own bits ([XTISA] 7.1). A 16-bit instruction is the first
two bytes of the word. BBC, BBS, BBCI and BBSI number the bits from the most significant bit in a big-endian
configuration ("msbFirst", [XTISA] 6).

### The register window

The state keeps a0-a15 as a plain view (`ar`) of the physical registers (`phys`). An instruction that moves the
window (ENTRY, RETW, ROTW, WSR.WINDOWBASE, RFWO, RFWU, a window exception) writes the view back and reads the new
view (`XTENSA-ROTATE`). IA-64's register stack (`src/isa/ia64/frame.lisp`) and QEMU do the same. Before an
instruction names an AR of quad q, the window overflow check of [XTISA] 4.7.1.3 runs (`:ar` of `DEFXT`).

### Choices where the manual is not specific

- ENTRY with as above a3, or with CWOE 0: an illegal instruction exception, as QEMU does. The manual says
  "undefined".
- RETW with CWOE 0, with a0[31:30] 0, or when the nearest set bit of WindowStart below WindowBase is not the one
  that a0 names: an illegal instruction exception, as QEMU does.
- SLLI with a shift field of 0, ANY4, ALL4, ANY8 and ALL8 with an unaligned bs: `undefined`.
- QUOS of -2^31 by -1: -2^31 (not detected, [XTISA] 6).
- Without the Unaligned Exception Option, the low bits of an unaligned address are ignored ([XTISA] 6, L32I).
- The loop-back does not follow a taken branch to LEND ([XTISA] 4.3.2.4; QEMU checks only the fall-through).
- DFPU iterative division and square-root sequences (`DIV0/SQRT0/NEXP01/ADDEXP/DIVN` with `MKDADJ/MKSADJ/ADDEXPM`)
  follow [QEMUXT]'s sequence model: `MKDADJ` computes `fs / fr` and `MKSADJ` computes `sqrt(fs)` in the FCR rounding
  mode with IEEE FSR flags, `ADDEXPM` moves the result, and the remaining helper steps are no-ops; `MADDN` computes
  round-to-nearest-even FMA without updating FSR.

## Refused (named, never a wrong result)

An option that the model lists in `:undescribed` is refused: its instructions and special registers stop the
step with stop 3, and `xtensa-refused` names the kind. In a configuration without the option, the same words are
illegal instructions. All single- and double-precision FP (`:fp`, `:dfp`), Debug, MMU/TLB, Cache/IMP, Timer, Processor ID,
Thread Pointer, External Registers, Extended L32R (`LITBASE`), and Coprocessor (`CPENABLE`) options are
described across `de233`, `kc705be`, and `lx106`, so `:undescribed` is `()` on all three models.

A configuration without the Exception Option cannot deliver an exception: the step is refused.

Not described and not refused (the words are illegal): SIMCALL, the FLIX bundles, ATOMCTL, the MPU, the region
protection, and the options of LX7 that the RC-2010.1 manual does not have.

## Tests

`tests/isa/xtensa`, in the build's configuration and in the two others:

- `xtensa_sem`: 149 checks on values worked by hand from the manual's operations (101 in `lx106`).
- `xtensa_enc`: 189 forms and a program of 143 bytes with labels against llvm-mc-22 [LLVMMC-XT]
  (`encref.py` writes `encref.lisp`). In `kc705be`, each word decodes back to its own instruction. llvm-mc-22 has
  no SSA8B, L32AI or S32RI, so these three are not checked.
- `xtensa_opts`: 16 checks on `de233` options (threadptr, external regs, timer, single-precision FPU, TLB, BREAK).
- `xtensa_dfp`: 340 checks on `de233` (encodings, CPENABLE traps, 64-bit loads/stores and alignment, arithmetic across
  all 4 rounding modes, NaN propagation, FMA precision, div/sqrt sequences, conversions, comparisons, conditional
  moves) and 19 checks on `kc705be` and `lx106` (no `:undescribed` options; DFP words decode as illegal).
- `xtensa_prog`, `lower_xtensa`, `xtensa_dfpprog`, and `lower_xtensa_dfp`: programs evaluated and lowered to C.
  `xtensa_prog`'s registers are the same as on qemu-xtensa and qemu-xtensaeb [QEMUXT-RUN]. On gcc 14.2, the lowered
  test stops at `unix.c:657` (`-Werror=format-truncation`), as on main.

## Next

`docs/todo.md`, "Xtensa".
