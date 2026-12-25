<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# Sharp SM8500 / SM8521 (`src/isa/sm8500`)

Declarative description of the Sharp **SM8500** 8-bit big-endian microcontroller architecture and its **SM8521** variant (used in the Tiger Game.com), in package `ISA.SM8500` (`[MAME]` `src/devices/cpu/sm8500/sm8500.cpp`, `sm85ops.h`).

## Architectural State (`state.lisp`)

- **Address space:** 16-bit (`0000h–FFFFh`), big-endian 16-bit pairs, pointers, and vectors.
- **Working register file:** `R0–R15` (8-bit) and `RR0–RR14` (even 16-bit big-endian pairs), mapped into internal RAM page 0 at base `(PS0 & F8h)` via `PS0[7:3]` (Register Bank Pointer).
- **Special registers:** `PC` (16-bit), `SP` (16-bit or 8-bit `SPL` when `SYS.6 = 1`), `PS0`, `PS1`, `SYS`, `IE0`/`IE1`, `IR0`/`IR1`.
- **Flags (`PS1`, MSB to LSB):** `C(7)` `Z(6)` `S(5)` `V(4)` `D(3)` `H(2)` `B(1)` `I(0)`.

## Models (`model/`)

- `sm8521`: Sharp SM8521 MCU (`5.5296 MHz`, 1 KiB internal RAM, `DM` external data-memory prefix).

## Instruction Set (`exec.lisp`, `alu.lisp`)

Covers `CLR`, `NEG`, `COM`, `RR`, `RL`, `RRC`, `RLC`, `SRL`, `SRA`, `SLL`, `DA`, `SWAP`, `INC`, `DEC`, `ADD`, `ADC`, `SUB`, `SBC`, `AND`, `OR`, `XOR`, `CMP`, `ADDW`, `SUBW`, `ADCW`, `SBCW`, `ANDW`, `ORW`, `XORW`, `CMPW`, `INCW`, `DECW`, `MOV`, `MOVW`, `PUSH`, `POP`, `PUSHW`, `POPW`, `BR`, `JMP`, `CALL`, `CALR`, `RET`, `IRET`, `DBNZ`, `MULT`, `DIV`, `BIT`, `BSET`, `BCLR`, `BTST`, `EXTS`, `DM`, `STOP`, `HALT`, `DI`, `EI`, `RCF`, `SCF`, `CCF`, and `NOP`.

## Documented Gaps

- Opcode byte placements for extended/bit/indirect addressing groups and exact cycle counts require cross-checking against the Sharp SM8521 manual and MAME `sm85ops.h` (`*(unverified)*`).
- No host-isel pair or native recompiler glue yet; executes via the generated `sm8500-execute` decision-tree interpreter.
