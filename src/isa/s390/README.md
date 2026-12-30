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
| `bus.lisp` | Only with `XSPE_S390_BUS` (`src/sys/s390`, `src/sys/virt/s390x`, `s390_bus370`, `s390_busz`): every `mem`/`set-mem` of an instruction through `dat.lisp` (`s360`/`s370`) or `zdat.lisp` (`s370xa`/`esa390`/`zarch`), an access exception ending the instruction |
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
| `genx.lisp`, `lock.lisp` | The general instructions of the later facilities: high word, distinct operands, load and store on condition 2, relative-long operands, traps, bit-field rotates, interlocked access, the clocks and hints (`genx.lisp`); PERFORM LOCKED OPERATION and COMPARE AND SWAP AND STORE (`lock.lisp`) |
| `str.lisp`, `cmpsc.lisp` | Long moves and compares, searches, CKSM, translation and the UTF conversions; COMPRESSION CALL |
| `bfp.lisp`, `hfpx.lisp` | The rest of binary floating point (short, long and extended, over `bfp128.lisp`) and of hexadecimal floating point |
| `dfp.lisp`, `dfpins.lisp`, `pfpo.lisp` | Decimal floating point: the arithmetic, the instructions, and PERFORM FLOATING-POINT OPERATION between the three radices |
| `cpacf.lisp` | The message-security assist: the queries, AES (ECB, CBC, CFB, OFB, CTR, XTS, CMAC, GCM), SHA-1, SHA-2, GHASH |
| `zdat.lisp` | Storage as the control instructions of S/370-XA and later see it: prefixing, keys, DAT with region, segment and page tables, access-register translation, the translation exceptions with their identification |
| `ctlz.lisp`, `zlink.lisp`, `zspace.lisp` | The control instructions of S/370-XA and later: the PSW, keys, table entries, clocks, STSI, SIGP, PTFF; linkage (PC, PR, PT, the linkage stack, access registers, subspaces, traces); moves between spaces and with keys |
| `facil.lisp` | The facility list (STFL, STFLE), transactions, the assists, and the instructions that are refused by name |
| `css.lisp` | The channel subsystem's instructions over a machine's subchannels (`s390-css-start` and the others, notinline: no subchannel here, CC 3) |
| `zint.lisp` | The program, supervisor-call, external, I/O and restart interruptions of S/370-XA, ESA/390 and z/Architecture (`z-program-interrupt`, `z-interrupts`) with their assigned storage locations |
| `exec.lisp` | Per-model decoders (`<model>-decode16/32/48`), executors, `<model>-step`, `<model>-run`, `<model>-start` |
| `asm.lisp`, `enc.lisp` | Compile-time test assembler (`s390-encode`, `s390-assemble`) and run-time encoders (`s390-enc/<name>`) |

## Coverage

Each encoding of a model has a body, except those that are refused by name:

| Model | Encodings | Refused by name |
| --- | --- | --- |
| `s360` | 408 | 0 |
| `s370` | 416 | 0 |
| `s370xa` | 402 | 1 (SIE) |
| `esa390` | 402 | 2 (SIE, SIGA) |
| `zarch` | 1244 | 17 |

An encoding of the table that is described only for other levels is an operation exception in a model. So is an instruction whose facility the CPU does not have and that is not named below: TBEGINC, PGIN and PGOUT, and the PCI instructions, which the table does not have.

`s390-refused` gives the reason of a refusal. The CPU stops (`s390-stop` 3) with the instruction not done:

| Code | What | Why |
| --- | --- | --- |
| `+refused-nnpa+` | The 29 tensor functions of NNPA (codes 16-21, 32-35, 49-53, 64-67, 80, 81, 96, 97, 112-115, 240, 241) | Not described yet. The query (code 0) says that only itself is installed; a code that the manual does not assign gets the response 0002 |
| `+refused-nnp-tiny+` | VCRNF of a number from half of the least NNP number up to that number, with the underflow mask zero | [ZPOP] figure 24-4 rounds by the least subnormal number, and the format has none |
| `+refused-implicit-trace+` | LCTL and LCTLG that turn on branch, mode or ASN tracing in CR12 | Each branch would have to write a trace entry. TRACE and TRACG are described |
| `+refused-measurement+` | LCCTL, LPCTL, LSCTL, QCTRI, QSI, SCCTR, SPCTR, ECCTR, EPCTR, ECPGA | The CPU has no counters and takes no samples |
| `+refused-bear+` | LBEAR, STBEAR | The breaking-event address is not kept: each branch would have to store it |
| `+refused-activity+` | QPACI | The CPU has no processor-activity counters |
| `+refused-concurrent+` | PFCR | [ZPOP] does not have it |
| `+refused-interpretive+` | SIE | [ZPOP] and [ESAPOP] do not describe its state description |
| `+refused-adapter+` | SIGA | [ZPOP] and [ESAPOP] do not describe it |

These answer their query, which shows nothing else as installed; another function is a specification exception, as the manual says: DFLTCC, SORTL, and in the message-security assist DEA and TDEA, encrypted keys, SHA-3, HMAC, the random numbers and the elliptic curves.

Transactions: the CPU has the transactional-execution facility with the ineffective-nonconstrained-transaction facility. TBEGIN sets condition code 1, and nothing is ever in a transaction ([ZPOP] 7-463).

Not done: PER events, machine checks, the enhanced monitor, instruction-execution protection, multiple epochs. Without `XSPE_S390_BUS` the operands of ordinary instructions run on the flat storage (and only the control instructions translate through `zdat.lisp`); with `XSPE_S390_BUS`, ordinary loads, stores and instruction fetches on `s370xa`, `esa390` and `zarch` also translate through `zdat.lisp` (primary, secondary, home and access-register modes, 4K keys and prefixing).

Where the manual leaves a choice to the model, one fixed result is given. The long instructions do at most 4096 bytes and then set condition code 3. In the vector facility the elements that a single-element control leaves out and the bytes that VLBB does not load are zeros, a VLGV or VLVG index counts modulo the elements, and VSCHP and VSCSHP use the low three bits of their scale.

These points are read from the manual's general rules and not from a sentence about the instruction *(unverified)*: VCFN rounds by the FPC's mode; the NNP nonnumeric value keeps the sign of its source; the element index of a VCRNF exception counts the eight sources from left to right; CFC and UPT are in the `s370xa` model.

## One instruction from its word

The tests of single instructions use `tests/isa/s390/one.lisp`: `(t1 NAME FORM STATE WANT)` runs one step from a state and compares. From an encoded word, with the storage flat:

```lisp
(let ((cpu (make-s390)))
  (s390-store 32 #x1000 #xB9040012)      ; LGR 1,2
  (zarch-start cpu #x1000)               ; AMODE 64, CR0 with the AFP bit, supervisor state
  (setf (aref (s390-g cpu) 2) 5)         ; then the state
  (zarch-step cpu)
  (list (s390-exc cpu) (s390-dxc cpu) (s390-cc cpu) (aref (s390-g cpu) 1)))
```

`s390-psw-hi` has bits 0-63 of the PSW without the condition code, the program mask and the addressing mode, which are `s390-cc`, `s390-pm` and `s390-amode`. Bit 45 of CR0 opens the 16 floating-point registers and the FPC, bit 46 the vector registers. `z-program-interrupt` then takes the interruption of the exception, with its codes in low storage.

## Calling conventions

`abi.lisp` has `s390x-sysv` ([S390XABI]), `s390-sysv` ([S390ABI]) and `s390-zos`, XPLINK for AMODE 64 ([ZOSLINK]). `src/core/abi.lisp` has no key for these facts, which are in the comments there: XPLINK's stack pointer is 2048 less than the frame's address; a long double, a 128-bit integer and most structs are passed and returned by address; XPLINK's float arguments are numbered by themselves but take a doubleword of the argument list.

## Regenerating `gen/opcodes.lisp`

Configure with `-DXSPE_REGEN=ON` and run `ninja s390-regen` (tested by `s390_regen`). The generator (`tools/isagen/s390.lisp`) reads GNU binutils' `opcodes/s390-opc.c` and `opcodes/s390-opc.txt` ([BINUTILS]).
