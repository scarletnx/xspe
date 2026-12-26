<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/isa/cp1610: General Instrument CP1610

General Instrument CP1610 (CP1600 family) 16-bit microprocessor with 10-bit instruction words
("decles"), used in the Mattel Intellivision console (`src/sys/intv/`).

## Architecture (`[GI-CP1600]`, `[MAME]`)

- **Registers**: Eight 16-bit registers `R0`–`R7` (`gpr` file):
  - `R0`–`R3`: general-purpose registers (also shift/rotate and `GSWD` targets).
  - `R4`–`R5`: auto-increment indirect address registers (post-incremented on indirect reads/writes).
  - `R6`: upward-growing stack pointer (post-incremented on `MVO@`/`PSHR`, pre-decremented on `MVI@`/`PULR`/ALU indirect reads).
  - `R7`: 16-bit program counter (word-addressed `0000h`–`FFFFh`; indirect via `R7` forms immediate addressing).
- **Flags (`flags`, 8-bit)**:
  - `S` (bit 7, Sign), `Z` (bit 6, Zero), `O` (bit 5, Overflow), `C` (bit 4, Carry; 1 = no borrow on `SUB`/`CMP`),
  - `I` (bit 3, Interrupt Enable), `D` (bit 2, `SDBD` Double Byte Data prefix active), `INTRM` (bit 1, non-interruptible instruction inhibit).
- **Instruction Groups (all 1024 10-bit decles)**:
  - Implied & control (`000h`–`007h`, `030h`–`03Fh`): `HLT`, `SDBD`, `EIS`, `DIS`, `J`/`JE`/`JD`/`JSR`/`JSRE`/`JSRD`, `TCI`, `CLRC`, `SETC`, `GSWD`, `NOP`, `SIN`, `RSWD`.
  - Single-register (`008h`–`02Fh`): `INCR`, `DECR`, `COMR`, `NEGR`, `ADCR`.
  - Shift & rotate by 1 or 2 bits (`040h`–`07Fh`, `R0`–`R3`): `SWAP`, `SLL`, `RLC`, `SLLC`, `SLR`, `SAR`, `RRC`, `SARC` (right shifts and `SWAP` set `S` from bit 7).
  - Register-to-register (`080h`–`1FFh`): `MOVR`, `ADDR`, `SUBR`, `CMPR`, `ANDR`, `XORR`.
  - Conditional branches (`200h`–`23Fh`): 16 conditions (`B`, `BC`/`BLGE`, `BOV`, `BPL`, `BEQ`, `BLT`, `BLE`, `BUSC`, `NOPP`, `BNC`/`BLLT`, `BNOV`, `BMI`, `BNEQ`, `BGE`, `BGT`, `BESC`) and `BEXT`.
  - Direct, indirect and immediate memory operations (`240h`–`3FFh`): `MVO`, `MVI`, `ADD`, `SUB`, `CMP`, `AND`, `XOR` with `SDBD` double-byte read support.

## Layout

| File | Role |
|---|---|
| `files.cmake` | Load order for `ISA.CP1610` |
| `package.lisp` | `:isa.cp1610` package and exports |
| `model/cp1610.lisp` | `cp1610` CPU model (`defmodel`) |
| `state.lisp` | `defisa`, `cp1610` state struct, `defregs`, `defexceptions`, `defcontrol`, `defmem` |
| `bus.lisp` | `notinline` 16-bit word memory and `BEXT` bus callbacks |
| `exec.lisp` | Complete 10-bit `definsn` decoder, executor, cycle timings, interrupt delivery, `cp1610-step`, `cp1610-run` |
| `asm.lisp` | Compile-time CP1610 assembler (`cp1610-assemble`) |
