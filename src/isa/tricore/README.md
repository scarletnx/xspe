<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/isa/tricore: Infineon TriCore (TC1.3 through TC1.6.2)

One description for the Infineon TriCore 32-bit microcontroller/DSP architecture (package `ISA.TRICORE`), instantiated for each CPU model in `XSPE_TRICORE_MODELS` (`tc13`, `tc131`, `tc16`, `tc161`, `tc162`).

## Layout

| File | Contents |
| --- | --- |
| `package.lisp` | Package `ISA.TRICORE` exports |
| `model.lisp`, `model/*.lisp` | CPU models, each with a 16-bit and a 32-bit little-endian ISA (`<model>-16`, `<model>-32`) |
| `state.lisp` | The `tricore` state, the TINs, the PSW, PCXI and ICR layouts, split-immediate helpers |
| `deftc.lisp` | `deftricoreenc`, `deftricorecsfr`, and `deftricore`, which defines an instruction in each model that has it (`:since`) |
| `gen/opcodes.lisp`, `gen/csfr.lisp` | 827 encodings and 114 CSFRs from QEMU (`tools/isagen/tricore.lisp`, target `tricore-regen`) |
| `manenc.lisp` | What the manual has and QEMU's tables do not: WAIT, CACHEI.I (4 encodings) and 42 CSFRs |
| `mmu.lisp` | The checks of an access: alignment, segments, privilege, the range MPU of TC1.6.1 and later |
| `sys.lisp` | CSFRs and their protection, contexts, call depth, CALL/RET/RFE/BISR, DEBUG and RFM |
| `alu.lisp` | Integer arithmetic, compares, shifts, address arithmetic, MUL/MADD/MSUB, DIV, DVINIT |
| `pack.lisp` | Packed `.B` and `.H` arithmetic, compares, shifts |
| `bits.lisp` | Counts, EXTR/INSERT/IMASK/DEXTR, `.T` logic, IXMAX/IXMIN, DVSTEP/DVADJ, PACK/UNPACK, CRC, SHUFFLE |
| `dsp.lisp` | The `.H` and `.Q` multiplies, multiply-adds and multiply-subtracts |
| `fpu.lisp` | Single precision, its conversions and PSW flags |
| `mem.lisp` | Loads, stores and read-modify-writes in every addressing mode, circular and bit-reverse too; cache ops |
| `branch.lisp` | Jumps, LOOP, CALL, FCALL/FRET, JL/JI |
| `exc.lisp` | Trap and interrupt entry, FCD, `tc-reset` |
| `exec.lisp` | Per model: decoders, executors, `<model>-step`, `-run`, `-start`, `-sys-start` |
| `asm.lisp`, `enc.lisp` | Compile-time assembler (`tc-encode`, `tc-assemble`), run-time encoders (`tc-enc/<name>`) |
| `abi.lisp`, `cabi.cmake` | The EABI ([TCEABI]) |

## Coverage

There are 831 encodings, and each model describes all that it has. One of a later model is an illegal
opcode there (trap class 2, TIN 1), as the hardware's is.

| Model | Described | Of later models |
| --- | --- | --- |
| `tc13` | 777 | 54 |
| `tc131` | 784 | 47 |
| `tc16` | 818 | 13 |
| `tc161` | 823 | 8 |
| `tc162` | 831 | 0 |

The first model of an instruction is QEMU's; for CMPSWAP.W, SWAPMSK.W, FCALL and FRET, which QEMU gives
to every model, it is TC1.6 *(unverified)*. TC1.8 is not a model: the generated table has none of its new
encodings (64-bit floating point, hypervisor instructions), which are only in [TC18ARCH].

## What is refused

The machine stops with one of these codes, and never goes on with a wrong result:

| Code | What |
| --- | --- |
| `+refused-old-mpu+` | SYSCON.PROTEN on TC1.3 to TC1.6: the protection sets before TC1.6.1. No public Infineon manual was found |
| `+refused-break-interrupt+` | SWEVT actions 4 and up: breakpoint interrupts and the other events |
| `+refused-trigger+` | EXEVT, CREVT and the trigger events TR0 to TR7 while core debug is on |
| `+refused-tps+` | SYSCON.TPROTEN: the temporal protection timers |
| `+refused-fpu-trap+` | The enables of FPU_TRAP_CON: asynchronous FPU traps |

These are missing without a stop: the performance counters (CCTRL) do not count, and CPU_ID and CORE_ID
have no product's value (CPU_ID is the model's number) *(unverified)*. The number of MPU ranges depends on
the product; it is 16 data and 8 code ranges on `tc161`, and 18 and 10 on `tc162` *(unverified)*.

## Where this differs from QEMU

On random operands every register, 16-bit, branch and memory instruction gives QEMU's registers and PSW,
except in the cases below, where the manual decides.

| Case | Here | QEMU |
| --- | --- | --- |
| N of 2 or 3 in a `.H` or `.Q` multiply | reserved: N's low bit | shifts by N |
| EXTR, EXTR.U with POS + WIDTH > 32 | undefined: the bits there are | undefined: what its shifts leave |
| FTOQ31, FTOQ31Z, Q31TOF | described | illegal opcode |
| UPDFL | changes only the flags its mask selects | clears FS, FI, FV, FZ and FU that the mask leaves out |
| WAIT | waits | not decoded |
| CACHEI.I | described | not decoded |
| PCXI on TC1.6.1 and later | PCPN 29:22, PIE 21, UL 20 | sets these, and the TC1.3 bits too |
| DVINIT.B, DVINIT.H on `tc13` | V as the rule says | V always 0 (it shifts the bit out) |
| Alignment, GRWP, MPP, MPN, MEM, MPR, MPW, MPX, PSE, FCD | trap | not checked |
| DEBUG with DBGSR.DE 1, RFM | the action of SWEVT; the monitor's return | nothing; a partial return |
| MTCR to an ENDINIT-protected CSFR while the board protects it | no change | written |
| Trap entry | the context saved has the D15 of before; ICR.IE 0; PSW.IO 2 | it has the TIN; IE stays; IO is 3 from User-1 |

## Regenerating `gen/`

Configure with `-DXSPE_REGEN=ON` and run `ninja tricore-regen` (tested by `tricore_opcodes_regen` and `tricore_csfr_regen`). The generator (`tools/isagen/tricore.lisp`) reads QEMU's `target/tricore/tricore-opcodes.h` and `target/tricore/csfr.h.inc` ([QEMU-TRICORE]).
