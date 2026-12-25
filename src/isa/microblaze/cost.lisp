;;;; cost.lisp - Xilinx MicroBlaze GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declarative cycle cost model for Xilinx/AMD MicroBlaze (5-stage pipelined
;;;; FPGA soft-core RISC with optional barrel shifter, hardware mul/div and
;;;; single-precision FPU) derived from GCC's gcc/config/microblaze/microblaze.cc
;;;; (microblaze_rtx_costs) and gcc/config/microblaze/microblaze.md [GCC16]
;;;; *(unverified)*: 1-cycle ALU, 2-cycle barrel shift/load, 3-cycle mul,
;;;; 34-cycle idiv, 6-cycle fadd/fmul, 30-cycle fdiv, 29-cycle fsqrt.
;;;;
;;;; Row format: (kind (:x latency reciprocal-throughput uops "ports" source)).
;;;; Sources: :gcc (GCC MD / rtx_costs), :gcc-soft (soft-FP / libcall).

(in-package :isa.microblaze)

(defarchcost microblaze-gcc :isa :microblaze :unit :cycle
  :doc "Xilinx/AMD MicroBlaze 5-stage soft-core RISC cost model from GCC microblaze.cc and microblaze.md [GCC16] *(unverified)*"
  :props (:source "GCC gcc/config/microblaze/microblaze.cc, microblaze.md [GCC16]"
          :dispatch 1
          :gpr-regs 32
          :load-use-latency 2
          :mispredict 3
          :taken-branch-penalty 2
          :ports ("ALU" "BS" "MEM" "MUL" "DIV" "FPU" "BR"))
  :rows
  ((:alu (:x 1 1 1 "ALU" :gcc))
   (:shift (:x 2 1 1 "BS" :gcc))
   (:mul (:x 3 1 1 "MUL" :gcc))
   (:mulh (:x 3 1 1 "MUL" :gcc))
   (:div32 (:x 34 34 1 "DIV" :gcc))
   (:div64 (:x 78 78 60 "" :gcc-soft))
   (:select (:x 1 1 1 "ALU" :gcc))
   (:setcc (:x 1 1 1 "ALU" :gcc))
   (:carry (:x 1 1 1 "ALU" :gcc))
   (:bitcnt (:x 1 1 1 "ALU" :gcc))
   (:bitmanip (:x 2 1 1 "BS" :gcc))
   (:bitdeposit (:x 2 1 1 "BS" :gcc))
   (:branch (:x 1 1 1 "BR" :gcc))
   (:load (:x 2 1 1 "MEM" :gcc))
   (:store (:x 1 1 1 "MEM" :gcc))
   (:atomic (:x 4 4 2 "MEM" :gcc))
   (:fence (:x 3 3 1 "MEM" :gcc))
   (:pause (:x 4 4 1 "" :gcc))
   (:timestamp (:x 4 4 1 "ALU" :gcc))
   (:crc (:x 10 10 8 "ALU" :gcc-soft))
   (:libm (:x 56 52 32 "" :gcc-soft))
   (:fadd (:x 6 1 1 "FPU" :gcc))
   (:fmul (:x 6 1 1 "FPU" :gcc))
   (:fma (:x 12 2 2 "FPU" :gcc))
   (:fdiv32 (:x 30 30 1 "FPU" :gcc))
   (:fdiv64 (:x 110 110 70 "" :gcc-soft))
   (:fsqrt32 (:x 29 29 1 "FPU" :gcc))
   (:fsqrt64 (:x 120 120 75 "" :gcc-soft))
   (:frcp (:x 30 30 1 "FPU" :gcc))
   (:fround (:x 6 1 1 "FPU" :gcc))
   (:fminmax (:x 4 2 2 "FPU" :gcc))
   (:fcmp (:x 3 1 1 "FPU" :gcc))
   (:fcvt (:x 20 20 14 "" :gcc-soft))
   (:cvt-i2f (:x 6 1 1 "FPU" :gcc))
   (:cvt-f2i (:x 6 1 1 "FPU" :gcc))
   (:mov-f2i (:x 1 1 1 "ALU" :gcc))
   (:mov-i2f (:x 1 1 1 "ALU" :gcc))))

(defun mb-insn-cost (insn &optional (model 'microblaze-gcc))
  "-> the cost-entry of MicroBlaze instruction INSN under MODEL, and the kind it is priced as."
  (let ((i (if (symbolp insn) (find-insn 'microblaze insn) insn)))
    (when (insn-body i)
      (cost-sem-entry (insn-body i) model nil i))))

(defun mb-insn-cost-units (insn &optional (model 'microblaze-gcc))
  "INSN's price as the matcher sums it (COST-UNITS); nil without semantics."
  (cost-units (mb-insn-cost insn model)))
