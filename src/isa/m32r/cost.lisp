;;;; cost.lisp - Renesas M32R/M32R2 GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declarative cycle cost model for Mitsubishi/Renesas M32R/M32RX/M32R2
;;;; (dual-issue 16+16 parallel packet O-pipe + S-pipe RISC + DSP) derived from
;;;; GCC's gcc/config/m32r/m32r.cc (m32r_rtx_costs, m32r_issue_rate) and
;;;; gcc/config/m32r/m32r.md [GCC16] *(unverified)*: 1-cycle ALU/shift, 3-cycle
;;;; load/multiply, 37-cycle non-pipelined divide, soft-FP.
;;;;
;;;; Row format: (kind (:x latency reciprocal-throughput uops "ports" source)).
;;;; Sources: :gcc (GCC MD / rtx_costs), :gcc-soft (soft-FP / libcall).

(in-package :isa.m32r)

(defarchcost m32r-gcc :isa :m32r :unit :cycle
  :doc "Renesas M32R/M32R2 dual-issue 16-bit-pair RISC cost model from GCC m32r.cc and m32r.md [GCC16] *(unverified)*"
  :props (:source "GCC gcc/config/m32r/m32r.cc, m32r.md [GCC16]"
          :dispatch 2
          :gpr-regs 16
          :load-use-latency 3
          :mispredict 3
          :taken-branch-penalty 2
          :ports ("O" "S"))
  :rows
  ((:alu (:x 1 0.5 1 "O S" :gcc))
   (:shift (:x 1 1 1 "O" :gcc))
   (:mul (:x 3 3 1 "O" :gcc))
   (:mulh (:x 3 3 1 "O" :gcc))
   (:div32 (:x 37 37 1 "O" :gcc))
   (:div64 (:x 84 84 64 "" :gcc-soft))
   (:select (:x 1 0.5 1 "O S" :gcc))
   (:setcc (:x 1 0.5 1 "O S" :gcc))
   (:carry (:x 1 1 1 "O" :gcc))
   (:bitcnt (:x 6 6 6 "O S" :gcc-soft))
   (:bitmanip (:x 1 1 1 "O" :gcc))
   (:bitdeposit (:x 3 3 3 "O S" :gcc))
   (:branch (:x 1 1 1 "O S" :gcc))
   (:load (:x 3 1 1 "S" :gcc))
   (:store (:x 1 1 1 "S" :gcc))
   (:atomic (:x 4 4 1 "S" :gcc))
   (:fence (:x 3 3 1 "S" :gcc))
   (:pause (:x 4 4 1 "" :gcc))
   (:timestamp (:x 4 4 1 "O" :gcc))
   (:crc (:x 10 8 8 "O S" :gcc-soft))
   (:libm (:x 60 56 40 "" :gcc-soft))
   (:fadd (:x 30 30 24 "" :gcc-soft))
   (:fmul (:x 34 34 26 "" :gcc-soft))
   (:fma (:x 60 60 48 "" :gcc-soft))
   (:fdiv32 (:x 64 64 50 "" :gcc-soft))
   (:fdiv64 (:x 116 116 84 "" :gcc-soft))
   (:fsqrt32 (:x 68 68 54 "" :gcc-soft))
   (:fsqrt64 (:x 124 124 90 "" :gcc-soft))
   (:frcp (:x 60 60 46 "" :gcc-soft))
   (:fround (:x 24 24 20 "" :gcc-soft))
   (:fminmax (:x 14 14 10 "" :gcc-soft))
   (:fcmp (:x 12 12 8 "" :gcc-soft))
   (:fcvt (:x 24 24 20 "" :gcc-soft))
   (:cvt-i2f (:x 22 22 18 "" :gcc-soft))
   (:cvt-f2i (:x 22 22 18 "" :gcc-soft))
   (:mov-f2i (:x 1 0.5 1 "O S" :gcc))
   (:mov-i2f (:x 1 0.5 1 "O S" :gcc))))

(defun m32r-insn-cost (insn &optional (model 'm32r-gcc))
  "-> the cost-entry of M32R instruction INSN (an insn-info or its name) under
   MODEL, and the kind it is priced as; nil when INSN has no semantics."
  (let ((i (if (symbolp insn) (find-insn 'm32r insn) insn)))
    (when (insn-body i)
      (cost-sem-entry (insn-body i) model nil i))))

(defun m32r-insn-cost-units (insn &optional (model 'm32r-gcc))
  "INSN's price as the matcher sums it (COST-UNITS); nil without semantics."
  (cost-units (m32r-insn-cost insn model)))
