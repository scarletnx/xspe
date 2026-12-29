# src/isa/h8300: the Hitachi/Renesas H8/300 family

Package `ISA.H8300`. One declarative description of the Hitachi/Renesas
H8/300 CPU family. Each CPU model is a `defmodel` (`model/<name>.lisp`) and
its own 32-bit big-endian ISA over the shared `h8-cpu` state. The build loads
the models of `XSPE_H8300_MODELS` (all four by default).

| Model | Level | Address space | Registers | Control registers | Table (binutils) |
|---|---|---|---|---|---|
| `h8300` | 1 | 16-bit (64 KiB) | 16-bit R0-R7 (R0H/R0L..R7H/R7L) | CCR | `AV_H8` (149 encodings) |
| `h8300h` | 2 | 24-bit (16 MiB) | 32-bit ER0-ER7 (E0-E7, R0-R7) | CCR | `AV_H8`, `AV_H8H` (256 encodings) |
| `h8s` | 3 | 24-bit (16 MiB) | 32-bit ER0-ER7 | CCR, EXR, MACH/MACL | + `AV_H8S` (310 encodings) |
| `h8sx` | 4 | 32-bit (4 GiB) | 32-bit ER0-ER7 | CCR, EXR, MACH/MACL, VBR, SBR | + `AV_H8SX` (851 encodings) |

## Files

| File | Contents |
|---|---|
| `package.lisp`, `model.lisp`, `model/*.lisp` | package, model properties, the four CPU models |
| `state.lisp` | `h8-cpu` state (ER0-ER7, CCR, EXR, MACH/MACL, VBR, SBR, PC/NPC), big-endian memory, flag helpers |
| `defh8.lisp`, `gen/opcodes.lisp` | generated encodings from GNU binutils `include/opcode/h8300.h` (`tools/isagen/h8300.lisp`), `defh8` |
| `alu.lisp` | arithmetic, logic, shifts, rotates, multiply, divide, decimal adjust, sign/zero extend, H8S MAC |
| `move.lisp` | `MOV.B`/`W`/`L` in all addressing modes, `LDM.L`/`STM.L`, `EEPMOV`, `TAS`, H8SX `MOVA`/`MOVMD`/`MOVSD` |
| `sx.lisp` | the H8SX general addressing modes: `MOV`, arithmetic, logic, shifts, bit fields, conditional bit operations, `BRA`/`BSR` on a bit and `MOVA` on any memory operand |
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

- Each encoding of each model has a meaning (149, 256, 310 and 851); none is
  refused. `h8300_enc` checks it. The semantics are from the software manuals
  ([H8300H-SM], [H8S-SM], [H8SX-SM]).
- An H8SX instruction with a general address has a prefix word and one to
  three words that hold its two operands. The generator makes one encoding
  for each shape of the first two words (`mov.l.ea.ea`, `add.w.i16.ea`,
  `alu.l.d16.ea`), and `sx.lisp` decodes the rest at run time. A form that
  the manual does not list is an illegal instruction.
- MAC keeps the flags of the multiplier (`h8-mulf`), which `STMAC` copies to
  CCR. The machine writes `h8-macs` (SYSCR.MACS, the saturating mode) and
  `h8-exr-valid` (interrupt control modes 2 and 3: EXR on the stack, the
  interrupt level in I2 to I0, trace).
- `BRA/S` has a real delay slot. An instruction of more than one word, or one
  that changes the PC, is an illegal slot instruction there.
- An illegal instruction stops the CPU (`stop` 2). The vector numbers of the
  illegal instruction exceptions are in the hardware manuals, which were not
  read. The trace vector, 5, is *(unverified: from memory)*, and so are the
  rules that I2 to I0 take the level of an accepted interrupt and that I is
  set in the interrupt control modes 2 and 3 as in the others.
- Block transfers (`EEPMOV`, `MOVMD`, `MOVSD`) run to their end: an interrupt
  is taken after them.
- "Not assured" results: a division by zero or one that overflows leaves its
  destination as it was. The low byte that `STC.W` writes is the register
  again.
- Normal mode (`-mn`: 16-bit addresses on the later CPUs) is not a model.
- `MOV.L ERs,@(d:32,ERd)` runs with the third byte `0erd` (the code tables of
  [H8300H-SM]) and with `1erd` (one of its pages, and what gas writes).
- A shift by a register or an immediate of 0 leaves C as it was; the manual
  only says that C has the last bit shifted out.
- CPU core only (no on-chip peripheral timers, SCI or interrupt controller yet).

## Tests

`tests/isa/h8300`: `h8300_enc` (every generated encoding, round-trip encoders
and hand-checked instruction words across all four models), `h8300_sem`
(concrete execution of ALU, flags, shifts, mul/div, MAC, bit ops, branches,
calls/returns, `TRAPA`, `LDM`/`STM`, `EEPMOV`, `MOVMD`/`MOVA` per model), and
`h8300_prog` / `lower_h8300` (assembled programs evaluated and lowered to C99).
