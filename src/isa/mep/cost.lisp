;;;; cost.lisp - Toshiba MeP GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declarative cycle cost model for Toshiba MeP (MeP-c4 5-stage 32-bit RISC
;;;; core) derived from historical GCC 6 gcc/config/mep/mep.c (mep_rtx_costs)
;;;; and gcc/config/mep/mep.md (removed in GCC 7) *(unverified)*: 1-cycle
;;;; ALU/shift, 2-cycle load, 3-cycle multiply, 36-cycle iterative divide,
;;;; hardware repeat/erepeat loops, soft-FP on the base core.
;;;;
;;;; Note: MEP-INSN-COST defaults to MEP-GCC; MEP-INSN-COST-UNITS keeps
;;;; GENERIC-CPU as its default parameter so tests/golden/mep_m68k.out stays
;;;; stable (pass 'mep-gcc explicitly to price in MEP-GCC units).
;;;;
;;;; Row format: (kind (:x latency reciprocal-throughput uops "ports" source)).
;;;; Sources: :gcc (GCC MD / rtx_costs), :gcc-soft (soft-FP / libcall).

(in-package :isa.mep)

(defarchcost mep-gcc :isa :mep :unit :cycle
  :doc "Toshiba MeP-c4 32-bit RISC cost model from historical GCC 6 mep.c and mep.md *(unverified)*"
  :props (:source "Historical GCC 6 gcc/config/mep/mep.c, mep.md"
          :dispatch 1
          :gpr-regs 16
          :load-use-latency 2
          :mispredict 3
          :taken-branch-penalty 2
          :ports ("ALU" "MEM" "MUL" "DIV" "BR"))
  :rows
  ((:alu (:x 1 1 1 "ALU" :gcc))
   (:shift (:x 1 1 1 "ALU" :gcc))
   (:mul (:x 3 1 1 "MUL" :gcc))
   (:mulh (:x 4 2 2 "MUL" :gcc))
   (:div32 (:x 36 36 1 "DIV" :gcc))
   (:div64 (:x 80 80 60 "" :gcc-soft))
   (:select (:x 1 1 1 "ALU" :gcc))
   (:setcc (:x 1 1 1 "ALU" :gcc))
   (:carry (:x 1 1 1 "ALU" :gcc))
   (:bitcnt (:x 10 10 10 "ALU" :gcc-soft))
   (:bitmanip (:x 2 2 1 "ALU" :gcc))
   (:bitdeposit (:x 4 4 4 "ALU" :gcc))
   (:branch (:x 1 1 1 "BR" :gcc))
   (:load (:x 2 1 1 "MEM" :gcc))
   (:store (:x 1 1 1 "MEM" :gcc))
   (:atomic (:x 4 4 1 "MEM" :gcc))
   (:fence (:x 3 3 1 "MEM" :gcc))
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

(defun mep-insn-cost (insn &optional (model 'mep-gcc))
  "Return the core cost-entry of MeP instruction INSN under MODEL."
  (let ((i (if (symbolp insn) (find-insn 'mep insn) insn)))
    (when (and i (insn-body i))
      (cost-sem-entry (insn-body i) model 'mep i))))

(defun mep-insn-cost-units (insn &optional (model 'generic-cpu))
  "Return integer cost units for MeP instruction INSN under MODEL, preferring 16-bit over 32-bit on ties."
  (let* ((name (if (symbolp insn) insn (insn-name insn)))
         (base (or (let ((e (mep-insn-cost insn model)))
                     (and e (cost-units e)))
                   1000))
         (fetch (if (= (mep-insn-len name) 4) 500 250)))
    (+ base fetch)))
