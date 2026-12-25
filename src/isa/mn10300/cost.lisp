;;;; cost.lisp - Panasonic AM33/MN10300 GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declarative cycle cost model for Matsushita/Panasonic AM33/AM33-2/MN10300
;;;; derived from GCC's gcc/config/mn10300/mn10300.cc (mn10300_rtx_costs) and
;;;; gcc/config/mn10300/mn10300.md [GCC16] *(unverified)*: 7-stage AM33-2
;;;; pipeline, 1-cycle ALU/shift/bsch, 2-cycle load, 3-cycle mul/MAC, 38-cycle
;;;; iterative divide, hardware single/double FPU on AM33-2.
;;;;
;;;; Note: MN10300-INSN-COST keeps GENERIC-CPU as its default parameter so
;;;; tests/golden/mn10300_cost.out stays stable; (core:arch-cost-model :mn10300)
;;;; returns MN10300-GCC.
;;;;
;;;; Row format: (kind (:x latency reciprocal-throughput uops "ports" source)).
;;;; Sources: :gcc (GCC MD / rtx_costs), :gcc-soft (soft / libcall).

(in-package :isa.mn10300)

(defarchcost mn10300-gcc :isa :mn10300 :unit :cycle
  :doc "Panasonic AM33/AM33-2/MN10300 cost model from GCC mn10300.cc and mn10300.md [GCC16] *(unverified)*"
  :props (:source "GCC gcc/config/mn10300/mn10300.cc, mn10300.md [GCC16]"
          :dispatch 2
          :gpr-regs 16
          :load-use-latency 2
          :mispredict 4
          :taken-branch-penalty 2
          :ports ("ALU" "MEM" "MUL" "FPU" "BR"))
  :rows
  ((:alu (:x 1 1 1 "ALU" :gcc))
   (:shift (:x 1 1 1 "ALU" :gcc))
   (:mul (:x 3 1 1 "MUL" :gcc))
   (:mulh (:x 3 1 1 "MUL" :gcc))
   (:div32 (:x 38 38 1 "MUL" :gcc))
   (:div64 (:x 84 84 64 "" :gcc-soft))
   (:select (:x 1 1 1 "ALU" :gcc))
   (:setcc (:x 1 1 1 "ALU" :gcc))
   (:carry (:x 1 1 1 "ALU" :gcc))
   (:bitcnt (:x 1 1 1 "ALU" :gcc))
   (:bitmanip (:x 1 1 1 "ALU" :gcc))
   (:bitdeposit (:x 3 3 3 "ALU" :gcc))
   (:branch (:x 1 1 1 "BR" :gcc))
   (:load (:x 2 1 1 "MEM" :gcc))
   (:store (:x 1 1 1 "MEM" :gcc))
   (:atomic (:x 4 4 1 "MEM" :gcc))
   (:fence (:x 3 3 1 "MEM" :gcc))
   (:pause (:x 4 4 1 "" :gcc))
   (:timestamp (:x 4 4 1 "ALU" :gcc))
   (:crc (:x 10 8 8 "ALU" :gcc-soft))
   (:libm (:x 44 36 22 "" :gcc-soft))
   (:fadd (:x 4 1 1 "FPU" :gcc))
   (:fmul (:x 4 1 1 "FPU" :gcc))
   (:fma (:x 5 1 1 "FPU" :gcc))
   (:fdiv32 (:x 16 16 1 "FPU" :gcc))
   (:fdiv64 (:x 30 30 1 "FPU" :gcc))
   (:fsqrt32 (:x 18 18 1 "FPU" :gcc))
   (:fsqrt64 (:x 32 32 1 "FPU" :gcc))
   (:frcp (:x 6 2 1 "FPU" :gcc))
   (:fround (:x 4 1 1 "FPU" :gcc))
   (:fminmax (:x 3 1 1 "FPU" :gcc))
   (:fcmp (:x 2 1 1 "FPU" :gcc))
   (:fcvt (:x 4 1 1 "FPU" :gcc))
   (:cvt-i2f (:x 4 1 1 "FPU" :gcc))
   (:cvt-f2i (:x 4 1 1 "FPU" :gcc))
   (:mov-f2i (:x 2 1 1 "ALU FPU" :gcc))
   (:mov-i2f (:x 2 1 1 "ALU FPU" :gcc))))

(defun mn10300-insn-cost (insn &optional (model 'generic-cpu) (isa (mn-model-isa (first (mn-models)))))
  "-> the cost-entry of MN10300 instruction INSN (an insn-info or its name) under
   MODEL, and the kind it is priced as; nil when INSN has no semantics."
  (let ((i (if (symbolp insn) (find-insn isa insn) insn)))
    (when (insn-body i)
      (cost-sem-entry (insn-body i) model nil i))))

(defun mn10300-insn-cost-units (insn &optional (model 'generic-cpu) (isa (mn-model-isa (first (mn-models)))))
  "INSN's price as the matcher sums it (COST-UNITS); nil without semantics."
  (cost-units (mn10300-insn-cost insn model isa)))
