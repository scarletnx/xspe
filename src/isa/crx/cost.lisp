;;;; cost.lisp - National Semiconductor CompactRISC CRX GCC-derived CPU cost model and pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declarative cycle cost model for the National Semiconductor CompactRISC CRX
;;;; 32-bit embedded RISC processor, derived from historical GCC
;;;; gcc/config/crx/crx.c (crx_rtx_costs) and crx.md (present through GCC 4.6
;;;; prior to removal in GCC 4.7)
;;;; *(unverified: recalled from historical GCC crx backend tables)*.
;;;;
;;;; Key timings: 5-stage in-order pipeline, 1-cycle 32-bit ALU/shift/CMOV/
;;;; S<cc>/CNTL/bit ops, 2-cycle load-to-use and taken branch/CMPB, 3-cycle
;;;; pipelined 32x32 multiply/MAC, and libgcc soft-div and soft-float.
;;;; Uses DEFARCHCOST so *COST-CPU* is never overwritten.

(in-package :isa.crx)

(defarchcost crx-gcc :isa :crx :unit :cycle
  :doc "National Semiconductor CompactRISC CRX 32-bit historical GCC 4.6 cost model *(unverified)*"
  :props (:gcc-backend "crx"
          :gcc-version "4.6"
          :word-bits 32
          :gpr-regs 16
          :vector-regs 0
          :dispatch 1
          :issue-width 1
          :pipeline :in-order-5stage
          :load-use-latency 2
          :taken-branch-penalty 1
          :mispredict 1
          :has-hw-mul t
          :has-hw-div nil
          :has-fpu nil
          :soft-float t
          :ports ("ALU" "MAC" "LSU" "BR"))
  :rows
  ((:alu        (:x 1   1   1   "ALU" :gcc))
   (:shift      (:x 1   1   1   "ALU" :gcc))
   (:mul        (:x 3   1   1   "MAC" :gcc))
   (:mulh       (:x 3   1   1   "MAC" :gcc))
   (:div32      (:x 95  95  35  ""    :libgcc))
   (:div64      (:x 280 280 80  ""    :libgcc))
   (:select     (:x 1   1   1   "ALU" :gcc))
   (:setcc      (:x 1   1   1   "ALU" :gcc))
   (:carry      (:x 1   1   1   "ALU" :gcc))
   (:bitcnt     (:x 1   1   1   "ALU" :gcc))
   (:bitmanip   (:x 1   1   1   "ALU" :gcc))
   (:bitdeposit (:x 3   3   3   "ALU" :gcc))
   (:branch     (:x 2   1   1   "BR"  :gcc))
   (:load       (:x 2   1   1   "LSU" :gcc))
   (:store      (:x 1   1   1   "LSU" :gcc))
   (:atomic     (:x 3   3   1   "LSU" :gcc))
   (:fence      (:x 1   1   1   "ALU" :gcc))
   (:pause      (:x 2   2   1   "ALU" :gcc))
   (:timestamp  (:x 2   1   1   "LSU" :gcc))
   (:crc        (:x 14  14  10  ""    :libgcc))
   (:libm       (:x 310 310 95  ""    :libgcc))
   (:fadd       (:x 35  35  24  ""    :libgcc))
   (:fmul       (:x 28  28  18  ""    :libgcc))
   (:fma        (:x 63  63  42  ""    :libgcc))
   (:fdiv32     (:x 85  85  50  ""    :libgcc))
   (:fdiv64     (:x 240 240 110 ""    :libgcc))
   (:fsqrt32    (:x 95  95  55  ""    :libgcc))
   (:fsqrt64    (:x 260 260 120 ""    :libgcc))
   (:frcp       (:x 85  85  50  ""    :libgcc))
   (:fround     (:x 28  28  20  ""    :libgcc))
   (:fminmax    (:x 14  14  10  ""    :libgcc))
   (:fcmp       (:x 16  16  12  ""    :libgcc))
   (:fcvt       (:x 35  35  24  ""    :libgcc))
   (:cvt-i2f    (:x 28  28  18  ""    :libgcc))
   (:cvt-f2i    (:x 28  28  18  ""    :libgcc))
   (:mov-f2i    (:x 1   1   1   "ALU" :gcc))
   (:mov-i2f    (:x 1   1   1   "ALU" :gcc))))

(defun crx-insn-cost (insn &optional (model 'crx-gcc))
  "-> the cost-entry of CRX instruction INSN (an insn-info or its name) under
   MODEL (default CRX-GCC; GENERIC-CPU also supported), and the kind it is
   priced as; nil when INSN has no semantics."
  (let ((i (if (symbolp insn) (find-insn 'crx insn) insn)))
    (when (and i (insn-body i))
      (let ((*isa-context* (insn-isa i)))
        (cost-sem-entry (insn-body i) model (insn-isa i) i)))))

(defun crx-insn-cost-units (insn &optional (model 'crx-gcc))
  "INSN's price as the matcher sums it (COST-UNITS); nil without semantics."
  (cost-units (crx-insn-cost insn model)))
