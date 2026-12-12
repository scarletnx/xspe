<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# SM89: NVIDIA Ada Lovelace shaders

Ada Lovelace (SM89) is a bidirectional host/guest 128-bit SASS ISA
(usable as a GPU host alongside CUDA/PTX, and as a guest ISA for future
systems such as Q35). One warp has 32 lanes; each lane has R0-R254/RZ
and P0-P6/PT, and the warp shares uniform registers UR0-UR62/URZ and
uniform predicates UP0-UP6/UPT.

| File | Contents |
|---|---|
| `state.lisp` | `defisa sm89` (128-bit words), lane & warp state in `docs/norm.md` vocabulary, scheduling control-code bitfield helpers (bits 105-125: stall, yield, barriers, wait mask, reuse) |
| `defsm.lisp` | `defsm89enc`, `defsm89`, `defsm89-alu` (expanding one body over all lane and uniform operand forms) |
| `gen/enc.lisp` | 385 encodings: Ampere-family base encodings verified against `[DOCUMENTSASS]` `sm_89_instructions.txt`, plus Ada Lovelace `QMMA` |
| `int.lisp` | IADD3, IMAD (.WIDE, .HI), IMNMX, SEL, FLO, POPC, BREV, IABS, SGXT, MOV, LEA, LOP3, SHF, PRMT, P2R, UP2UR, R2P, CS2R, R2UR and their uniform forms |
| `fpu.lisp` | FADD, FMUL, FFMA, FMNMX, FSET, FSETP, FSEL, FSWZADD, MUFU, DADD, DMUL, DFMA, DSETP, F2F, F2I, I2F, I2FP, F2IP, FRND, HADD2, HMUL2, HFMA2, HMNMX2, HSETP2, and Ada FP8 F2FP |
| `pred.lisp` | ISETP, PLOP3 and uniform forms, PSETP |
| `io.lisp` | ALD, AST, IPA, IPA.U, OUT, ISBERD, ISBEWR, S2R, S2UR, ULDC, ULDC.IDX |
| `ldst.lisp` | LDC, LDG, STG, LDS, STS, LDL, STL, ATOMG, RED, ATOMS, ATOMS.POPC.INC |
| `flow.lisp` | BRA, BRX, JMP, JMX, CALL, RET, LEPC, EXIT, KILL, NOP, DEPBAR, ERRBAR, BSSY, BSYNC, BREAK, WARPSYNC, MEMBAR, BAR, BMOV, STUB_SET, STUB_END |
| `warp.lisp` | SHFL, VOTE, UVOTE, MATCH, REDUX warp-wide collectives |
| `tensor.lisp` | HFMA2.MMA, MOVM, LDSM, HMMA, QMMA (Ada FP8) warp-matrix and tensor-core operations |
| `tex.lisp` | TEX, TLD, TLD4, TXQ, TMML, TXD, SULD.P, SUST.P, SURED, SUATOM |
| `exec.lisp` | `sm89-execute`, `sm89-decode`, `sm89-lane-step`, `sm89-warp-step`, `sm89-warp-run` |
| `asm.lisp` | `sm89-assemble` (with optional `:stall`, `:yield`, `:wr-bar`, `:rd-bar`, `:wait-mask`, `:reuse`), `sm89-program`, `sm89-disassemble` |
| `cost/sm89.lisp` | `defcostmodel sm89-sass` extracted from `[DOCUMENTSASS]` `sm_89_latencies.txt` (17 classes, pipeline occupancy, 12 pairwise TRUE/OUTPUT/ANTI matrices for GPR/UGPR/PRED/UPRED, operation-set memberships) |
| `cost.lisp` | `sm89-op-class`, `sm89-op-pipe`, `sm89-insn-cost`, `sm89-insn-cost-units`, `sm89-pair-latency` |

Other DocumentSASS SM scheduling models live in `src/isa/sm86/cost/sm86.lisp`
(SM86/87/88) and `src/isa/cuda/cost/sm{75,80,90,100,103,110,120}.lisp`
(Turing, Ampere GA100, Hopper, Blackwell).
