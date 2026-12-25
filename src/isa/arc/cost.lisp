;;;; cost.lisp - Synopsys ARC GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declarative cycle cost model for Synopsys ARC (ARC HS3x / ARC 700 scalar
;;;; pipeline) derived from GCC's gcc/config/arc/arc.cc (arc_rtx_costs,
;;;; arc_hs_costs, arc_700_costs) and gcc/config/arc/archs.md / arc700.md /
;;;; arc600.md [GCC16] *(unverified)*.
;;;;
;;;; Row format: (kind (:x latency reciprocal-throughput uops "ports" source)).
;;;; Sources: :gcc (GCC MD / rtx_costs), :gcc-soft (soft-FP / libcall).

(in-package :isa.arc)

(defarchcost arc-gcc :isa :arc :unit :cycle
  :doc "Synopsys ARC HS/700 32-bit RISC cost model from GCC arc.cc and archs.md/arc700.md [GCC16] *(unverified)*"
  :props (:source "GCC gcc/config/arc/arc.cc, archs.md, arc700.md, arc600.md [GCC16]"
          :dispatch 2
          :gpr-regs 32
          :load-use-latency 3
          :mispredict 5
          :taken-branch-penalty 1
          :ports ("ALU0" "ALU1" "MEM" "MUL" "DIV" "BR"))
  :rows
  ((:alu (:x 1 0.5 1 "ALU0 ALU1" :gcc))
   (:shift (:x 1 1 1 "ALU0" :gcc))
   (:mul (:x 3 1 1 "MUL" :gcc))
   (:mulh (:x 3 1 1 "MUL" :gcc))
   (:div32 (:x 12 12 1 "DIV" :gcc))
   (:div64 (:x 36 36 16 "" :gcc-soft))
   (:select (:x 1 0.5 1 "ALU0 ALU1" :gcc))
   (:setcc (:x 1 1 1 "ALU0" :gcc))
   (:carry (:x 1 1 1 "ALU0" :gcc))
   (:bitcnt (:x 1 1 1 "ALU0" :gcc))
   (:bitmanip (:x 1 1 1 "ALU0" :gcc))
   (:bitdeposit (:x 3 2 3 "ALU0 ALU1" :gcc))
   (:branch (:x 1 1 1 "BR" :gcc))
   (:load (:x 3 1 1 "MEM" :gcc))
   (:store (:x 1 1 1 "MEM" :gcc))
   (:atomic (:x 6 4 2 "MEM" :gcc))
   (:fence (:x 4 4 1 "MEM" :gcc))
   (:pause (:x 4 4 1 "" :gcc))
   (:timestamp (:x 4 2 1 "MEM" :gcc))
   (:crc (:x 8 6 6 "ALU0 ALU1" :gcc-soft))
   (:libm (:x 40 32 20 "" :gcc-soft))
   (:fadd (:x 4 1 1 "ALU0" :gcc))
   (:fmul (:x 4 1 1 "MUL" :gcc))
   (:fma (:x 5 1 1 "MUL" :gcc))
   (:fdiv32 (:x 15 15 1 "DIV" :gcc))
   (:fdiv64 (:x 28 28 1 "DIV" :gcc))
   (:fsqrt32 (:x 15 15 1 "DIV" :gcc))
   (:fsqrt64 (:x 28 28 1 "DIV" :gcc))
   (:frcp (:x 8 8 4 "DIV" :gcc))
   (:fround (:x 4 1 1 "ALU0" :gcc))
   (:fminmax (:x 2 1 1 "ALU0" :gcc))
   (:fcmp (:x 2 1 1 "ALU0" :gcc))
   (:fcvt (:x 4 1 1 "ALU0" :gcc))
   (:cvt-i2f (:x 4 1 1 "ALU0" :gcc))
   (:cvt-f2i (:x 4 1 1 "ALU0" :gcc))
   (:mov-f2i (:x 2 1 1 "ALU0" :gcc))
   (:mov-i2f (:x 2 1 1 "ALU0" :gcc))))

(defun arc-insn-cost (insn &optional (model 'arc-gcc))
  "-> the cost-entry of ARC instruction INSN under MODEL, and the kind it is priced as."
  (let ((i (if (symbolp insn)
               (or (find insn (isa-insn-list 'arc32) :key #'insn-name)
                   (find insn (isa-insn-list 'arc16) :key #'insn-name))
               insn)))
    (when (and i (insn-body i))
      (cost-sem-entry (insn-body i) model nil i))))

(defun arc-insn-cost-units (insn &optional (model 'arc-gcc))
  "INSN's price as the matcher sums it (COST-UNITS); nil without semantics."
  (cost-units (arc-insn-cost insn model)))
