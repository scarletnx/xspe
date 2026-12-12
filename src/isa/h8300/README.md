# src/isa/h8300: the Hitachi/Renesas H8/300 family

Package `ISA.H8300`. One declarative description of the Hitachi/Renesas
H8/300 CPU family. Each CPU model is a `defmodel` (`model/<name>.lisp`) and
its own 32-bit big-endian ISA over the shared `h8-cpu` state. The build loads
the models of `XSPE_H8300_MODELS` (all four by default).

| Model | Level | Address space | Registers | Control registers | Table (binutils) |
|---|---|---|---|---|---|
| `h8300` | 1 | 16-bit (64 KiB) | 16-bit R0-R7 (R0H/R0L..R7H/R7L) | CCR | `AV_H8` (167 encodings) |
| `h8300h` | 2 | 24-bit (16 MiB) | 32-bit ER0-ER7 (E0-E7, R0-R7) | CCR | `AV_H8`, `AV_H8H` (261 encodings) |
| `h8s` | 3 | 24-bit (16 MiB) | 32-bit ER0-ER7 | CCR, EXR, MACH/MACL | + `AV_H8S` (315 encodings) |
| `h8sx` | 4 | 32-bit (4 GiB) | 32-bit ER0-ER7 | CCR, EXR, MACH/MACL, VBR, SBR | + `AV_H8SX` (503 encodings) |

## Files

| File | Contents |
|---|---|
| `package.lisp`, `model.lisp`, `model/*.lisp` | package, model properties, the four CPU models |
| `state.lisp` | `h8-cpu` state (ER0-ER7, CCR, EXR, MACH/MACL, VBR, SBR, PC/NPC), big-endian memory, flag helpers |
| `defh8.lisp`, `gen/opcodes.lisp` | generated encodings from GNU binutils `include/opcode/h8300.h` (`tools/isagen/h8300.lisp`), `defh8` |
| `alu.lisp` | arithmetic, logic, shifts, rotates, multiply, divide, decimal adjust, sign/zero extend, H8S MAC |
| `move.lisp` | `MOV.B`/`W`/`L` in all addressing modes, `LDM.L`/`STM.L`, `EEPMOV`, `TAS`, H8SX `MOVA`/`MOVMD`/`MOVSD` |
| `bits.lisp` | bit manipulation on register, `@ERd`, `@aa:8` and H8S `@aa:16`/`@aa:32` prefixes |
| `flow.lisp` | all 16 conditional branches (`d:8`/`d:16`), `BSR`/`JMP`/`JSR`/`RTS`/`RTE`/`TRAPA`, `LDC`/`STC`/`ANDC`/`ORC`/`XORC` |
| `exc.lisp` | vector table dispatch, stack frames (16-bit vs 24/32-bit), `TRAPA`, interrupts and reset |
| `exec.lisp` | guest role: per-model executor, decoder, step, run and start (`define-h8300-cpu`) |
| `asm.lisp`, `enc.lisp` | compile-time assembler `h8300-assemble` and run-time encoders `h8300-enc/NAME` |

## Regenerating `gen/`

`cmake -DXSPE_REGEN=ON` configures `tools/isagen/h8300.lisp` against GNU
binutils' `include/opcode/h8300.h` (`[BINUTILS]`, `docs/refs.md`) and registers
the test `h8300_regen`; `ninja h8300-regen` rewrites `gen/opcodes.lisp`.

## Coverage and remaining limits

- `h8300` (167/167), `h8300h` (261/261) and `h8s` (315/315) have full guest
  semantics (zero undescribed opcodes).
- `h8sx` implements all 458 direct instructions (`MULS`/`MULU`/`DIVS`/`DIVU`,
  `MOVMD`/`MOVSD`, `MOVA`, `RTS/L`/`RTE/L`, `ADDX`/`SUBX.W/.L`, `VBR`/`SBR`,
  extended shifts and indexed loads/stores). The 45 collapsed H8SX general
  memory-to-memory addressing prefix families (`h8sx.pfx.*`) currently refuse
  with `+refused-undescribed+`.
- CPU core only (no on-chip peripheral timers, SCI or interrupt controller yet).

## Tests

`tests/isa/h8300`: `h8300_enc` (every generated encoding, round-trip encoders
and hand-checked instruction words across all four models), `h8300_sem`
(concrete execution of ALU, flags, shifts, mul/div, MAC, bit ops, branches,
calls/returns, `TRAPA`, `LDM`/`STM`, `EEPMOV`, `MOVMD`/`MOVA` per model), and
`h8300_prog` / `lower_h8300` (assembled programs evaluated and lowered to C99).
