;;;; cost.lisp - Intel Itanium (IA-64) instruction cost pricing and GCC-derived Itanium 2 EPIC cost model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Registers the declarative GCC-derived IA-64 cost model IA64-ITANIUM2-GCC
;;;; via DEFARCHCOST (without clobbering *COST-CPU*), modelling the 6-wide
;;;; EPIC VLIW Intel Itanium 2 (McKinley / Madison, 2 bundles = 6 instructions
;;;; per cycle: I0..I1, M0..M3, F0..F1, B0..B2) from GCC's
;;;; gcc/config/ia64/ia64.cc and itanium2.md [GCC16] *(unverified)* and
;;;; [ITANIUM].

(in-package :isa.ia64)

(defarchcost ia64-itanium2-gcc :isa :ia64 :unit :cycle
  :doc "Intel Itanium 2 (McKinley/Madison, 6-wide EPIC VLIW: 2 bundles/cycle, I0..I1 M0..M3 F0..F1 B0..B2) derived from GCC gcc/config/ia64/ia64.cc and itanium2.md [GCC16] *(unverified)*"
  :props (:source :gcc :gcc-backend "ia64" :gcc-tune "itanium2"
          :issue-width 6 :bundle-slots 3 :bundles-per-cycle 2 :epic t
          :in-order t :load-use-latency 1 :mispredict 6
          :l1i-line 64 :l1d-line 64 :gpr-regs 128 :vector-regs 128
          :features ("ia64" "itanium2" "brl" "fp82" "fpp"))
  :rows
  ((:alu        (:x 1   0.17 1 "I0 I1 M0 M1 M2 M3" :gcc))
   (:shift      (:x 1   0.5  1 "I0 I1"             :gcc))
   (:mul        (:x 4   0.5  1 "F0 F1"             :gcc))
   (:mulh       (:x 4   0.5  1 "F0 F1"             :gcc))
   (:div32      (:x 22  12.0 8 "F0 F1"             :gcc))
   (:div64      (:x 28  16.0 10 "F0 F1"            :gcc))
   (:select     (:x 1   0.25 1 "I0 I1 M0 M1"       :gcc))
   (:setcc      (:x 1   0.25 1 "I0 I1 M0 M1"       :gcc))
   (:carry      (:x 1   0.25 1 "I0 I1 M0 M1"       :gcc))
   (:bitcnt     (:x 2   1.0  1 "I0"                :gcc))
   (:bitmanip   (:x 1   0.5  1 "I0 I1"             :gcc))
   (:bitdeposit (:x 1   0.5  1 "I0 I1"             :gcc))
   (:branch     (:x 1   0.33 1 "B0 B1 B2"          :gcc))
   (:load       (:x 1   0.5  1 "M0 M1"             :gcc))
   (:store      (:x 1   0.5  1 "M2 M3"             :gcc))
   (:atomic     (:x 12  8.0  1 "M0"                :gcc))
   (:fence      (:x 8   8.0  1 "M0"                :gcc))
   (:pause      (:x 4   4.0  1 "I0 M0"             :gcc))
   (:timestamp  (:x 6   4.0  1 "M0"                :gcc))
   (:crc        (:x 8   4.0  4 "I0 I1"             :gcc))
   (:libm       (:x 20  12.0 16 "F0 F1"            :gcc))
   (:fadd       (:x 4   0.5  1 "F0 F1"             :gcc))
   (:fmul       (:x 4   0.5  1 "F0 F1"             :gcc))
   (:fma        (:x 4   0.5  1 "F0 F1"             :gcc))
   (:fdiv32     (:x 18  10.0 6 "F0 F1"             :gcc))
   (:fdiv64     (:x 24  14.0 8 "F0 F1"             :gcc))
   (:fsqrt32    (:x 20  12.0 7 "F0 F1"             :gcc))
   (:fsqrt64    (:x 26  16.0 9 "F0 F1"             :gcc))
   (:frcp       (:x 4   0.5  1 "F0 F1"             :gcc))
   (:fround     (:x 4   0.5  1 "F0 F1"             :gcc))
   (:fminmax    (:x 4   0.5  1 "F0 F1"             :gcc))
   (:fcmp       (:x 2   0.5  1 "F0 F1"             :gcc))
   (:fcvt       (:x 4   0.5  1 "F0 F1"             :gcc))
   (:cvt-i2f    (:x 4   0.5  1 "F0 F1"             :gcc))
   (:cvt-f2i    (:x 4   0.5  1 "F0 F1"             :gcc))
   (:mov-f2i    (:x 5   1.0  1 "M0"                :gcc))
   (:mov-i2f    (:x 6   1.0  1 "M0"                :gcc))
   ;; Multimedia (64-bit packed integer on I0/I1) and parallel FP (2xf32 on F0/F1)
   (:valu       (:x 2   0.5  1 "I0 I1"             :gcc))
   (:vcmp       (:x 2   0.5  1 "I0 I1"             :gcc))
   (:vshift     (:x 2   0.5  1 "I0 I1"             :gcc))
   (:vmul       (:x 2   0.5  1 "I0 I1"             :gcc))
   (:vshuf      (:x 2   0.5  1 "I0 I1"             :gcc))
   (:vperm      (:x 2   0.5  1 "I0 I1"             :gcc))
   (:vload      (:x 6   0.5  1 "M0 M1"             :gcc))
   (:vstore     (:x 1   0.5  1 "M2 M3"             :gcc))))

(defun ia64-insn-cost (insn &optional (model 'ia64-itanium2-gcc))
  "-> the cost-entry of IA-64 instruction INSN (an insn-info or its name) under
   MODEL (default IA64-ITANIUM2-GCC), and the kind it is priced as; nil without semantics"
  (let ((i (if (symbolp insn) (find-insn 'ia64 insn) insn)))
    (when (and i (insn-body i))
      (cost-sem-entry i model))))

(defun ia64-insn-cost-units (insn &optional (model 'ia64-itanium2-gcc))
  "INSN's price as the matcher sums it (COST-UNITS); nil without semantics"
  (cost-units (ia64-insn-cost insn model)))
