;;;; cost.lisp - Adapteva Epiphany GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declarative cycle cost model for Adapteva Epiphany dual-issue in-order
;;;; FP+IALU core derived from GCC's gcc/config/epiphany/epiphany.cc
;;;; (epiphany_rtx_costs) and gcc/config/epiphany/epiphany.md [GCC16]
;;;; *(unverified)*: 1-cycle IALU/shift, 2-cycle load, 4-stage pipelined
;;;; FPU/IALU2 (fadd/fmul/fma/imull), 3-cycle branch penalty, soft divide/f64.
;;;;
;;;; Note: EPIPHANY-INSN-COST keeps GENERIC-CPU as its default parameter so
;;;; tests/golden/epiphany_cost.out stays stable; (core:arch-cost-model :epiphany)
;;;; returns EPIPHANY-GCC.
;;;;
;;;; Row format: (kind (:x latency reciprocal-throughput uops "ports" source)).
;;;; Sources: :gcc (GCC MD / rtx_costs), :gcc-soft (soft-FP / libcall).

(in-package :isa.epiphany)

(defarchcost epiphany-gcc :isa :epiphany :unit :cycle
  :doc "Adapteva Epiphany dual-issue FP+IALU cost model from GCC epiphany.cc and epiphany.md [GCC16] *(unverified)*"
  :props (:source "GCC gcc/config/epiphany/epiphany.cc, epiphany.md [GCC16]"
          :dispatch 2
          :gpr-regs 64
          :load-use-latency 2
          :mispredict 3
          :taken-branch-penalty 3
          :ports ("IALU" "FPU" "MEM" "BR"))
  :rows
  ((:alu (:x 1 1 1 "IALU" :gcc))
   (:shift (:x 1 1 1 "IALU" :gcc))
   (:mul (:x 4 1 1 "FPU" :gcc))
   (:mulh (:x 4 1 1 "FPU" :gcc))
   (:div32 (:x 38 38 30 "" :gcc-soft))
   (:div64 (:x 80 80 60 "" :gcc-soft))
   (:select (:x 1 1 1 "IALU" :gcc))
   (:setcc (:x 1 1 1 "IALU" :gcc))
   (:carry (:x 1 1 1 "IALU" :gcc))
   (:bitcnt (:x 4 4 4 "IALU" :gcc))
   (:bitmanip (:x 1 1 1 "IALU" :gcc))
   (:bitdeposit (:x 3 3 3 "IALU" :gcc))
   (:branch (:x 1 1 1 "BR" :gcc))
   (:load (:x 2 1 1 "MEM" :gcc))
   (:store (:x 1 1 1 "MEM" :gcc))
   (:atomic (:x 8 8 2 "MEM" :gcc))
   (:fence (:x 4 4 1 "MEM" :gcc))
   (:pause (:x 4 4 1 "" :gcc))
   (:timestamp (:x 2 1 1 "IALU" :gcc))
   (:crc (:x 10 8 8 "IALU" :gcc-soft))
   (:libm (:x 48 40 24 "" :gcc-soft))
   (:fadd (:x 4 1 1 "FPU" :gcc))
   (:fmul (:x 4 1 1 "FPU" :gcc))
   (:fma (:x 4 1 1 "FPU" :gcc))
   (:fdiv32 (:x 24 24 16 "FPU" :gcc-soft))
   (:fdiv64 (:x 90 90 60 "" :gcc-soft))
   (:fsqrt32 (:x 28 28 18 "FPU" :gcc-soft))
   (:fsqrt64 (:x 100 100 64 "" :gcc-soft))
   (:frcp (:x 16 16 10 "FPU" :gcc-soft))
   (:fround (:x 4 1 1 "FPU" :gcc))
   (:fminmax (:x 4 2 2 "FPU" :gcc))
   (:fcmp (:x 4 1 1 "FPU" :gcc))
   (:fcvt (:x 20 20 14 "" :gcc-soft))
   (:cvt-i2f (:x 4 1 1 "FPU" :gcc))
   (:cvt-f2i (:x 4 1 1 "FPU" :gcc))
   (:mov-f2i (:x 1 1 1 "IALU" :gcc))
   (:mov-i2f (:x 1 1 1 "IALU" :gcc))))

(defun epiphany-insn-cost (insn &optional (model 'generic-cpu) (isa (ep-model-isa (first (ep-models)))))
  (let ((i (if (symbolp insn) (find-insn isa insn) insn)))
    (when (insn-body i)
      (cost-sem-entry (insn-body i) model nil i))))

(defun epiphany-insn-cost-units (insn &optional (model 'generic-cpu) (isa (ep-model-isa (first (ep-models)))))
  (cost-units (epiphany-insn-cost insn model isa)))
