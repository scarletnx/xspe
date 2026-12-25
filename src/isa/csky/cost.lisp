;;;; cost.lisp - C-SKY GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declarative cycle cost model for C-SKY CK810/CK860 (32-bit ABIv2 RISC with
;;;; hardware divider and FPUv2/FPUv3) derived from GCC's gcc/config/csky/csky.cc
;;;; (csky_rtx_costs) and gcc/config/csky/csky.md / csky_pipeline_ck810.md
;;;; [GCC16] *(unverified)*.
;;;;
;;;; Row format: (kind (:x latency reciprocal-throughput uops "ports" source)).
;;;; Sources: :gcc (GCC MD / rtx_costs), :gcc-soft (soft-FP / libcall).

(in-package :isa.csky)

(defarchcost csky-gcc :isa :csky :unit :cycle
  :doc "C-SKY CK810/CK860 32-bit RISC cost model from GCC csky.cc and csky.md [GCC16] *(unverified)*"
  :props (:source "GCC gcc/config/csky/csky.cc, csky.md [GCC16]"
          :dispatch 2
          :gpr-regs 32
          :load-use-latency 2
          :mispredict 5
          :taken-branch-penalty 1
          :ports ("ALU0" "ALU1" "MEM" "MUL" "FPU" "BR"))
  :rows
  ((:alu (:x 1 0.5 1 "ALU0 ALU1" :gcc))
   (:shift (:x 1 1 1 "ALU0" :gcc))
   (:mul (:x 3 1 1 "MUL" :gcc))
   (:mulh (:x 3 1 1 "MUL" :gcc))
   (:div32 (:x 18 18 1 "MUL" :gcc))
   (:div64 (:x 48 48 18 "" :gcc-soft))
   (:select (:x 1 1 1 "ALU0" :gcc))
   (:setcc (:x 1 1 1 "ALU0" :gcc))
   (:carry (:x 1 1 1 "ALU0" :gcc))
   (:bitcnt (:x 1 1 1 "ALU0" :gcc))
   (:bitmanip (:x 1 1 1 "ALU0" :gcc))
   (:bitdeposit (:x 1 1 1 "ALU0" :gcc))
   (:branch (:x 1 1 1 "BR" :gcc))
   (:load (:x 2 1 1 "MEM" :gcc))
   (:store (:x 1 1 1 "MEM" :gcc))
   (:atomic (:x 6 4 2 "MEM" :gcc))
   (:fence (:x 4 4 1 "MEM" :gcc))
   (:pause (:x 4 4 1 "" :gcc))
   (:timestamp (:x 4 2 1 "ALU0" :gcc))
   (:crc (:x 8 6 6 "ALU0 ALU1" :gcc-soft))
   (:libm (:x 40 32 20 "" :gcc-soft))
   (:fadd (:x 4 1 1 "FPU" :gcc))
   (:fmul (:x 4 1 1 "FPU" :gcc))
   (:fma (:x 5 1 1 "FPU" :gcc))
   (:fdiv32 (:x 14 14 1 "FPU" :gcc))
   (:fdiv64 (:x 26 26 1 "FPU" :gcc))
   (:fsqrt32 (:x 14 14 1 "FPU" :gcc))
   (:fsqrt64 (:x 26 26 1 "FPU" :gcc))
   (:frcp (:x 4 1 1 "FPU" :gcc))
   (:fround (:x 4 1 1 "FPU" :gcc))
   (:fminmax (:x 2 1 1 "FPU" :gcc))
   (:fcmp (:x 2 1 1 "FPU" :gcc))
   (:fcvt (:x 4 1 1 "FPU" :gcc))
   (:cvt-i2f (:x 4 1 1 "FPU" :gcc))
   (:cvt-f2i (:x 4 1 1 "FPU" :gcc))
   (:mov-f2i (:x 2 1 1 "ALU0 FPU" :gcc))
   (:mov-i2f (:x 2 1 1 "ALU0 FPU" :gcc))))

(defun csky-insn-cost (insn &optional (model 'csky-gcc) isa)
  "-> the cost-entry of C-SKY instruction INSN under MODEL, and the kind it is priced as."
  (let ((i (cond ((not (symbolp insn)) insn)
                 (isa (find-insn isa insn))
                 (t (loop for m in (reverse (csky-models))
                          for found = (find insn (isa-insn-list (csky-model-isa m)) :key #'insn-name)
                          when found return found)))))
    (when (and i (insn-body i))
      (cost-sem-entry (insn-body i) model nil i))))

(defun csky-insn-cost-units (insn &optional (model 'csky-gcc) isa)
  "INSN's price as the matcher sums it (COST-UNITS); nil without semantics."
  (cost-units (csky-insn-cost insn model isa)))
