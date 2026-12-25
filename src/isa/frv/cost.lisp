;;;; cost.lisp - Fujitsu FR-V VLIW GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declarative cycle cost model for Fujitsu FR-V VLIW (FR400 / FR550
;;;; multi-issue integer + memory + FPU + media SIMD pipes) derived from GCC's
;;;; gcc/config/frv/frv.cc (frv_rtx_costs, frv_issue_rate) and
;;;; gcc/config/frv/frv.md [GCC16] *(unverified)*.
;;;;
;;;; Row format: (kind (:x latency reciprocal-throughput uops "ports" source)).
;;;; Sources: :gcc (GCC MD / rtx_costs), :gcc-soft (soft / libcall).

(in-package :isa.frv)

(defarchcost frv-gcc :isa :frv :unit :cycle
  :doc "Fujitsu FR-V VLIW FR400/FR550 multi-issue cost model from GCC frv.cc and frv.md [GCC16] *(unverified)*"
  :props (:source "GCC gcc/config/frv/frv.cc, frv.md [GCC16]"
          :dispatch 4
          :gpr-regs 64
          :vector-regs 64
          :load-use-latency 3
          :mispredict 4
          :taken-branch-penalty 1
          :ports ("I0" "I1" "F0" "F1" "M0" "M1" "B0" "B1"))
  :rows
  ((:alu (:x 1 0.5 1 "I0 I1" :gcc))
   (:shift (:x 1 0.5 1 "I0 I1" :gcc))
   (:mul (:x 3 1 1 "I0" :gcc))
   (:mulh (:x 3 1 1 "I0" :gcc))
   (:div32 (:x 19 19 1 "I0" :gcc))
   (:div64 (:x 48 48 18 "" :gcc-soft))
   (:select (:x 1 0.5 1 "I0 I1" :gcc))
   (:setcc (:x 1 0.5 1 "I0 I1" :gcc))
   (:carry (:x 1 0.5 1 "I0 I1" :gcc))
   (:bitcnt (:x 1 1 1 "I0" :gcc))
   (:bitmanip (:x 1 0.5 1 "I0 I1" :gcc))
   (:bitdeposit (:x 2 1 2 "I0 I1" :gcc))
   (:branch (:x 1 0.5 1 "B0 B1" :gcc))
   (:load (:x 3 1 1 "I0" :gcc))
   (:store (:x 1 1 1 "I0" :gcc))
   (:atomic (:x 6 4 1 "I0" :gcc))
   (:fence (:x 4 4 1 "I0" :gcc))
   (:pause (:x 4 4 1 "" :gcc))
   (:timestamp (:x 3 1 1 "I0" :gcc))
   (:crc (:x 8 4 6 "I0 I1" :gcc-soft))
   (:libm (:x 36 28 18 "" :gcc-soft))
   (:fadd (:x 3 0.5 1 "F0 F1" :gcc))
   (:fmul (:x 3 0.5 1 "F0 F1" :gcc))
   (:fma (:x 4 0.5 1 "F0 F1" :gcc))
   (:fdiv32 (:x 15 15 1 "F0" :gcc))
   (:fdiv64 (:x 28 28 1 "F0" :gcc))
   (:fsqrt32 (:x 15 15 1 "F0" :gcc))
   (:fsqrt64 (:x 28 28 1 "F0" :gcc))
   (:frcp (:x 4 1 1 "F0" :gcc))
   (:fround (:x 3 1 1 "F0 F1" :gcc))
   (:fminmax (:x 2 0.5 1 "F0 F1" :gcc))
   (:fcmp (:x 2 0.5 1 "F0 F1" :gcc))
   (:fcvt (:x 3 1 1 "F0 F1" :gcc))
   (:cvt-i2f (:x 3 1 1 "F0 F1" :gcc))
   (:cvt-f2i (:x 3 1 1 "F0 F1" :gcc))
   (:mov-f2i (:x 2 1 1 "I0 F0" :gcc))
   (:mov-i2f (:x 2 1 1 "I0 F0" :gcc))
   (:valu (:x 1 0.5 1 "M0 M1" :gcc))
   (:vcmp (:x 1 0.5 1 "M0 M1" :gcc))
   (:vshift (:x 1 0.5 1 "M0 M1" :gcc))
   (:vmul (:x 3 0.5 1 "M0 M1" :gcc))
   (:vmul32 (:x 3 1 1 "M0 M1" :gcc))
   (:vshuf (:x 1 0.5 1 "M0 M1" :gcc))
   (:vperm (:x 2 0.5 1 "M0 M1" :gcc))
   (:vhadd (:x 2 0.5 1 "M0 M1" :gcc))
   (:vsad (:x 2 0.5 1 "M0 M1" :gcc))
   (:vcvt (:x 1 0.5 1 "M0 M1" :gcc))
   (:vload (:x 3 1 1 "I0" :gcc))
   (:vstore (:x 1 1 1 "I0" :gcc))))

(defun frv-insn-cost (insn &optional (model 'frv-gcc))
  "-> the cost-entry of FR-V instruction INSN under MODEL, and the kind it is priced as."
  (let ((i (if (symbolp insn) (find-insn 'frv insn) insn)))
    (when (and i (insn-body i))
      (cost-sem-entry (insn-body i) model nil i))))

(defun frv-insn-cost-units (insn &optional (model 'frv-gcc))
  "INSN's price as the matcher sums it (COST-UNITS); nil without semantics."
  (cost-units (frv-insn-cost insn model)))
