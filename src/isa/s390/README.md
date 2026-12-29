<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/isa/s390: System/360, System/370, S/370-XA, ESA/390 and z/Architecture

One description for the IBM System/360 through z/Architecture lineage (package `ISA.S390`), instantiated for each CPU model in `XSPE_S390_MODELS` (all five by default: `s360`, `s370`, `s370xa`, `esa390`, `zarch`).

## Layout

| File | Contents |
| --- | --- |
| `package.lisp` | Package `ISA.S390` exports |
| `model.lisp`, `model/*.lisp` | CPU models (`s360`, `s370`, `s370xa`, `esa390`, `zarch`), each defining three big-endian ISAs (`<model>-16`, `<model>-32`, `<model>-48`) for 2-, 4- and 6-byte instructions |
| `state.lisp` | `s390` state struct (16×64-bit GPRs, 16×64-bit FPRs, 32×128-bit VRs of which V0-V15 are the FPRs joined with their right halves (`s390-vr`, `set-s390-vr`), 16×32-bit ARs, 16×64-bit CRs, PSW/CC/PM/FPC, AMODE 24/31/64), addressing helpers, condition-code helpers, `defregs`, `defcontrol`, `defmem`, `defexceptions` |
| `defs390.lisp` | `defs390enc` (with `:archs`, the levels that have an encoding) and `defs390` (with `:since` and `:until`) per-model instruction definer |
| `gen/opcodes.lisp` | Generated canonical encodings from GNU binutils `opcodes/s390-opc.txt` and `opcodes/s390-opc.c` (`tools/isagen/s390.lisp`, target `s390-regen`) |
| `s370enc.lisp` | The S/370 instructions binutils lacks (SIO, SIOF, TIO, CLRIO, HIO, HDV, TCH, CLRCH, STIDC, SSK, ISK, RRB), from [S370POP] appendix B, kept to the S/360 and S/370 models (`:archs`) |
| `dat.lisp` | S/370 storage: DAT (2K/4K pages, 64K/1M segments), prefixing, the main storage's size, key-controlled and low-address protection, the R and C bits (`s370-access`, `s370-vread`, `s370-vwrite`), what an instruction tries before it changes anything (`probe-fetch`, `probe-store`, `try-fetch`, `try-unit`), `privileged` |
| `bus.lisp` | Only with `XSPE_S390_BUS` (the s390 machine): every `mem`/`set-mem` of an instruction through `dat.lisp`, an access exception ending the instruction |
| `psw.lisp` | The S/370 BC- and EC-mode PSW, the program, SVC, external (clock comparator, CPU timer, interval timer, interrupt key) and I/O interruptions with their assigned storage locations |
| `io.lisp` | The S/370 channel I/O instructions over the machine's channels (`s390-io-start` and the others, notinline: no channels here, CC 3) |
| `ctl370.lisp` | The S/370 control instructions (LPSW, SSM, STNSM, STOSM, SPKA, SSK, ISK, RRB, TPROT, LRA, PTLB, SPX, STPX, STIDP, STAP, SIGP, the clocks, MC, DIAG), TS and EX; `:until :s370` keeps the S/370 forms off the later models |
| `alu.lisp` | 32-bit and 64-bit signed/logical arithmetic, immediate slice ops, multiply/divide, bitwise logical, shifts, rotates, RISBG/FLOGR/POPCNT, comparisons and test-under-mask |
| `mem.lisp` | Scalar loads/stores (short and 20-bit signed long displacements), ICM/STCM, LA/LAY/LARL, LM/STM/LMG/STMG, SS character ops (MVC/CLC/NC/OC/XC/MVCL/CLCL/TR/TRT), byte-reverse ops, CS/CDS/CSG/CDSG |
| `branch.lisp` | Conditional/relative branches, BAL/BAS/BRAS/BSM/BASSM (24/31/64-bit link & addressing-mode switching), BCT/BXH/BXLE/BRCT, compare-and-branch (CRJ/CIJ/CRB/CIB), load/store on condition |
| `float.lisp` | FPR loads/stores, FPC access, IEEE 754 binary floating-point (BFP) arithmetic, comparisons and integer/float conversions |
| `hfp.lisp` | Hexadecimal floating point (HFP) from the S/370 manual ([S370POP] chapter 9): add and subtract (normalized, unnormalized, extended), compare, multiply (short to long, long, long to extended, extended), divide, halve, load rounded, the sign loads; exponent overflow, exponent underflow and significance under the program mask, floating-point divide |
| `sys.lisp` | SVC, SPM/IPM, SAM24/SAM31/SAM64/TAM, access/control register transfers, LPSW/LPSWE, packed BCD CVB/CVD |
| `decimal.lisp` | S/370 decimal instructions from [S370POP] chapters 7 and 8: AP/SP/ZAP/CP/MP/DP/SRP (packed operands up to 16 bytes as u128, data, decimal-overflow and decimal-divide exceptions), PACK/UNPK/MVO/MVN/MVZ (byte by byte, overlap as the manual gives it), ED/EDMK |
| `vec.lisp` | The vector facility (`zarch` only): the enablement check (in the definer `def-vector`), the register numbers with RXB, the element-size dispatch `with-es`, and the support instructions of [ZPOP] chapter 21, with LCBB |
| `vecint.lisp` | Vector integer instructions (chapter 22): logic, add to multiply and divide, 128-bit elements, shifts, sums, tests, GF(2) products |
| `vecstr.lisp` | Vector string instructions (chapter 23) with their condition codes |
| `bfp128.lisp`, `vecfp.lisp` | Binary floating point of an element in the short, long and extended formats (the extended one on 256-bit integers), and the vector instructions of chapter 24 with FPC flags and vector-processing exceptions |
| `vecdec.lisp` | Vector packed decimal (chapter 25), zoned and HFP conversions |
| `vecnnp.lisp` | The conversions of NNP-data-type 1 (chapter 26) and the query function of NNPA |
| `exec.lisp` | Per-model decoders (`<model>-decode16/32/48`), executors, `<model>-step`, `<model>-run`, `<model>-start` |
| `asm.lisp`, `enc.lisp` | Compile-time test assembler (`s390-encode`, `s390-assemble`) and run-time encoders (`s390-enc/<name>`) |

## Vector facility: coverage

All 209 vector encodings of `gen/opcodes.lisp` (every `v*`, WFC, WFK, LCBB and NNPA) have a body in the `zarch` model; the older models have none of them. With them `zarch` describes 677 of its 1244 encodings, and before them 468. The counts of the other models did not change: `s360` 140 of 408, `s370` 187 of 416, `s370xa` 155 of 402, `esa390` 217 of 402.

Two things are refused by name (`s390-refused`), because no public source gives their meaning or because they are a machine of their own:

| Code | What | Why |
| --- | --- | --- |
| `+refused-nnpa+` | The 29 tensor functions of NNPA (codes 16-21, 32-35, 49-53, 64-67, 80, 81, 96, 97, 112-115, 240, 241) | Not described yet. The query (code 0) says that only itself is installed; a code that the manual does not assign gets the response 0002 |
| `+refused-nnp-tiny+` | VCRNF of a number from half of the least NNP number up to that number, with the underflow mask zero | [ZPOP] figure 24-4 rounds by the least subnormal number, and the format has none |

Where the manual calls a result unpredictable, one fixed result is given: the elements that a single-element control leaves out and the bytes that VLBB does not load are zeros, a VLGV or VLVG index counts modulo the elements, and VSCHP and VSCSHP use the low three bits of their scale.

These points are read from the manual's general rules and not from a sentence about the instruction *(unverified)*: VCFN rounds by the FPC's mode; the NNP nonnumeric value keeps the sign of its source; the element index of a VCRNF exception counts the eight sources from left to right. The data exception code is put into the FPC only: assigned storage location 147 is not written, for the state has no field for the code.

## Regenerating `gen/opcodes.lisp`

Configure with `-DXSPE_REGEN=ON` and run `ninja s390-regen` (tested by `s390_regen`). The generator (`tools/isagen/s390.lisp`) reads GNU binutils' `opcodes/s390-opc.c` and `opcodes/s390-opc.txt` ([BINUTILS]).
