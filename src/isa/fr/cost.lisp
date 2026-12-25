;;;; cost.lisp - Fujitsu FR / FR30 / FR60 GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declarative cycle cost model for Fujitsu FR / FR30 / FR60 32-bit RISC
;;;; derived from GCC's gcc/config/fr30/fr30.cc (fr30_rtx_costs) and
;;;; gcc/config/fr30/fr30.md [GCC16] *(unverified)*: single-issue 5-stage
;;;; in-order pipeline, 1-cycle ALU/shift, 2-cycle load, 5-cycle 32x32 multiply,
;;;; 3-cycle 16x16 multiply, step-divide sequence, delayed branches, soft-FP.
;;;;
;;;; Row format: (kind (:x latency reciprocal-throughput uops "ports" source)).
;;;; Sources: :gcc (GCC MD / rtx_costs), :gcc-soft (soft-FP / libcall).

(in-package :isa.fr)

(defarchcost fr-gcc :isa :fr :unit :cycle
  :doc "Fujitsu FR30/FR60 32-bit RISC cost model from GCC fr30.cc and fr30.md [GCC16] *(unverified)*"
  :props (:source "GCC gcc/config/fr30/fr30.cc, fr30.md [GCC16]"
          :dispatch 1
          :gpr-regs 16
          :load-use-latency 2
          :mispredict 2
          :taken-branch-penalty 1
          :ports ("ALU" "MEM" "MUL" "BR"))
  :rows
  ((:alu (:x 1 1 1 "ALU" :gcc))
   (:shift (:x 1 1 1 "ALU" :gcc))
   (:mul (:x 5 5 1 "MUL" :gcc))
   (:mulh (:x 3 3 1 "MUL" :gcc))
   (:div32 (:x 36 36 35 "ALU" :gcc))
   (:div64 (:x 84 84 64 "" :gcc-soft))
   (:select (:x 1 1 1 "ALU" :gcc))
   (:setcc (:x 1 1 1 "ALU" :gcc))
   (:carry (:x 1 1 1 "ALU" :gcc))
   (:bitcnt (:x 10 10 10 "ALU" :gcc-soft))
   (:bitmanip (:x 2 2 1 "ALU" :gcc))
   (:bitdeposit (:x 4 4 4 "ALU" :gcc))
   (:branch (:x 2 1 1 "BR" :gcc))
   (:load (:x 2 1 1 "MEM" :gcc))
   (:store (:x 1 1 1 "MEM" :gcc))
   (:atomic (:x 4 4 1 "MEM" :gcc))
   (:fence (:x 2 2 1 "MEM" :gcc))
   (:pause (:x 4 4 1 "" :gcc))
   (:timestamp (:x 4 4 1 "ALU" :gcc))
   (:crc (:x 10 10 8 "ALU" :gcc-soft))
   (:libm (:x 64 64 42 "" :gcc-soft))
   (:fadd (:x 30 30 24 "" :gcc-soft))
   (:fmul (:x 36 36 28 "" :gcc-soft))
   (:fma (:x 64 64 50 "" :gcc-soft))
   (:fdiv32 (:x 68 68 52 "" :gcc-soft))
   (:fdiv64 (:x 120 120 88 "" :gcc-soft))
   (:fsqrt32 (:x 72 72 56 "" :gcc-soft))
   (:fsqrt64 (:x 130 130 94 "" :gcc-soft))
   (:frcp (:x 64 64 48 "" :gcc-soft))
   (:fround (:x 26 26 20 "" :gcc-soft))
   (:fminmax (:x 16 16 12 "" :gcc-soft))
   (:fcmp (:x 14 14 10 "" :gcc-soft))
   (:fcvt (:x 26 26 20 "" :gcc-soft))
   (:cvt-i2f (:x 24 24 18 "" :gcc-soft))
   (:cvt-f2i (:x 24 24 18 "" :gcc-soft))
   (:mov-f2i (:x 1 1 1 "ALU" :gcc))
   (:mov-i2f (:x 1 1 1 "ALU" :gcc))))

(defun fr-insn-cost (insn &optional (model 'fr-gcc))
  "-> the cost-entry of FR instruction INSN under MODEL, and the kind it is priced as."
  (let ((i (if (symbolp insn) (find-insn 'fr insn) insn)))
    (when (and i (insn-body i))
      (cost-sem-entry (insn-body i) model 'fr i))))

(defun fr-insn-cost-units (insn &optional (model 'fr-gcc))
  "INSN's price as the matcher sums it (COST-UNITS); nil without semantics."
  (cost-units (fr-insn-cost insn model)))
