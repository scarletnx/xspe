;;;; cost.lisp - Axis CRIS GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declarative cycle cost model for Axis CRIS v32 (ETRAX FS) derived from
;;;; GCC's gcc/config/cris/cris.cc (cris_rtx_costs) and gcc/config/cris/cris.md
;;;; [GCC16] *(unverified)*: 1-cycle ALU/shift, 2-cycle load, 1-cycle pipelined
;;;; multiply on CRISv32, 1-instruction branch delay slot, and soft divide/FP.
;;;;
;;;; Row format: (kind (:x latency reciprocal-throughput uops "ports" source)).
;;;; Sources: :gcc (GCC MD / rtx_costs), :gcc-soft (soft-FP / libcall).

(in-package :isa.cris)

(defarchcost cris-gcc :isa :cris :unit :cycle
  :doc "Axis CRIS v32 32-bit RISC cost model from GCC cris.cc and cris.md [GCC16] *(unverified)*"
  :props (:source "GCC gcc/config/cris/cris.cc, cris.md [GCC16]"
          :dispatch 1
          :gpr-regs 16
          :load-use-latency 2
          :mispredict 2
          :taken-branch-penalty 0
          :ports ("ALU" "MEM" "MUL" "BR"))
  :rows
  ((:alu (:x 1 1 1 "ALU" :gcc))
   (:shift (:x 1 1 1 "ALU" :gcc))
   (:mul (:x 1 1 1 "MUL" :gcc))
   (:mulh (:x 2 1 2 "MUL" :gcc))
   (:div32 (:x 36 36 34 "ALU" :gcc-soft))
   (:div64 (:x 80 80 64 "" :gcc-soft))
   (:select (:x 1 1 1 "ALU" :gcc))
   (:setcc (:x 1 1 1 "ALU" :gcc))
   (:carry (:x 1 1 1 "ALU" :gcc))
   (:bitcnt (:x 1 1 1 "ALU" :gcc))
   (:bitmanip (:x 1 1 1 "ALU" :gcc))
   (:bitdeposit (:x 3 3 3 "ALU" :gcc))
   (:branch (:x 1 1 1 "BR" :gcc))
   (:load (:x 2 1 1 "MEM" :gcc))
   (:store (:x 1 1 1 "MEM" :gcc))
   (:atomic (:x 8 8 4 "MEM" :gcc-soft))
   (:fence (:x 4 4 1 "MEM" :gcc))
   (:pause (:x 4 4 1 "" :gcc))
   (:timestamp (:x 4 4 1 "ALU" :gcc))
   (:crc (:x 10 10 8 "ALU" :gcc-soft))
   (:libm (:x 60 60 40 "" :gcc-soft))
   (:fadd (:x 28 28 24 "" :gcc-soft))
   (:fmul (:x 32 32 26 "" :gcc-soft))
   (:fma (:x 56 56 46 "" :gcc-soft))
   (:fdiv32 (:x 60 60 48 "" :gcc-soft))
   (:fdiv64 (:x 110 110 80 "" :gcc-soft))
   (:fsqrt32 (:x 64 64 50 "" :gcc-soft))
   (:fsqrt64 (:x 120 120 88 "" :gcc-soft))
   (:frcp (:x 56 56 44 "" :gcc-soft))
   (:fround (:x 24 24 20 "" :gcc-soft))
   (:fminmax (:x 14 14 10 "" :gcc-soft))
   (:fcmp (:x 12 12 8 "" :gcc-soft))
   (:fcvt (:x 24 24 20 "" :gcc-soft))
   (:cvt-i2f (:x 22 22 18 "" :gcc-soft))
   (:cvt-f2i (:x 22 22 18 "" :gcc-soft))
   (:mov-f2i (:x 1 1 1 "ALU" :gcc))
   (:mov-i2f (:x 1 1 1 "ALU" :gcc))))

(defun cris-insn-cost (insn &optional (model 'cris-gcc))
  "-> the cost-entry of CRIS instruction INSN under MODEL, or nil without semantics."
  (let ((i (if (symbolp insn) (find-insn 'cris insn) insn)))
    (when (insn-body i)
      (cost-sem-entry (insn-body i) model nil i))))

(defun cris-insn-cost-units (insn &optional (model 'cris-gcc))
  "INSN's price as the matcher sums it (COST-UNITS); nil without semantics."
  (cost-units (cris-insn-cost insn model)))
