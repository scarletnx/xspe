;;;; cost.lisp - LatticeMico32 GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declarative cycle cost model for LatticeMico32 (6-stage pipelined FPGA
;;;; soft-core RISC) derived from GCC's gcc/config/lm32/lm32.cc (lm32_rtx_costs)
;;;; and gcc/config/lm32/lm32.md [GCC16] *(unverified)*: 1-cycle ALU/barrel
;;;; shift, 3-cycle load and multiply, 34-cycle unpipelined divide, no branch
;;;; delay slot (4-cycle mispredict / 3-cycle taken penalty), soft-FP.
;;;;
;;;; Row format: (kind (:x latency reciprocal-throughput uops "ports" source)).
;;;; Sources: :gcc (GCC MD / rtx_costs), :gcc-soft (soft-FP / libcall).

(in-package :isa.lm32)

(defarchcost lm32-gcc :isa :lm32 :unit :cycle
  :doc "LatticeMico32 6-stage soft-core RISC cost model from GCC lm32.cc and lm32.md [GCC16] *(unverified)*"
  :props (:source "GCC gcc/config/lm32/lm32.cc, lm32.md [GCC16]"
          :dispatch 1
          :gpr-regs 32
          :load-use-latency 3
          :mispredict 4
          :taken-branch-penalty 3
          :ports ("ALU" "MEM" "MUL" "DIV" "BR"))
  :rows
  ((:alu (:x 1 1 1 "ALU" :gcc))
   (:shift (:x 1 1 1 "ALU" :gcc))
   (:mul (:x 3 1 1 "MUL" :gcc))
   (:mulh (:x 12 10 8 "MUL" :gcc-soft))
   (:div32 (:x 34 34 1 "DIV" :gcc))
   (:div64 (:x 76 76 60 "" :gcc-soft))
   (:select (:x 1 1 1 "ALU" :gcc))
   (:setcc (:x 1 1 1 "ALU" :gcc))
   (:carry (:x 2 2 2 "ALU" :gcc))
   (:bitcnt (:x 10 10 10 "ALU" :gcc-soft))
   (:bitmanip (:x 1 1 1 "ALU" :gcc))
   (:bitdeposit (:x 4 4 4 "ALU" :gcc))
   (:branch (:x 1 1 1 "BR" :gcc))
   (:load (:x 3 1 1 "MEM" :gcc))
   (:store (:x 1 1 1 "MEM" :gcc))
   (:atomic (:x 4 4 2 "MEM" :gcc))
   (:fence (:x 4 4 1 "MEM" :gcc))
   (:pause (:x 4 4 1 "" :gcc))
   (:timestamp (:x 1 1 1 "ALU" :gcc))
   (:crc (:x 10 10 8 "ALU" :gcc-soft))
   (:libm (:x 64 64 42 "" :gcc-soft))
   (:fadd (:x 32 32 24 "" :gcc-soft))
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

(defun lm32-insn-cost (insn &optional (model 'lm32-gcc))
  "-> the cost-entry of LatticeMico32 instruction INSN under MODEL, and the kind it is priced as."
  (let ((i (if (symbolp insn) (find-insn 'lm32 insn) insn)))
    (when (insn-body i)
      (cost-sem-entry (insn-body i) model nil i))))

(defun lm32-insn-cost-units (insn &optional (model 'lm32-gcc))
  "INSN's price as the matcher sums it (COST-UNITS); nil without semantics."
  (cost-units (lm32-insn-cost insn model)))
