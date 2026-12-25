;;;; cost.lisp - Andes NDS32 (AndeStar V3) GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declarative cycle-cost model derived from GCC gcc/config/nds32/nds32-cost.cc
;;;; and nds32-n13.md ([GCC16] *(unverified)*): AndesCore N13 8-stage single-issue
;;;; in-order 32-bit RISC pipeline with 3-cycle multiply, iterative hardware
;;;; divider, 2-cycle L1 load-use latency, and single/double-precision FPU.
;;;; Registered via DEFARCHCOST so the build's *COST-CPU* is never modified.

(in-package :isa.nds32)

(defarchcost nds32-n13-gcc :isa :nds32 :unit :cycle
  :doc "AndesCore N13 (NDS32 v3) cost model derived from GCC nds32-cost.cc/nds32-n13.md ([GCC16] *(unverified)*)"
  :props (:source "gcc/config/nds32/nds32-cost.cc, nds32-n13.md"
          :issue-width 1
          :in-order t
          :pipeline-stages 8
          :ports ("ALU" "MUL" "DIV" "LSU" "BR" "FPU"))
  :rows
  ((:alu (:x 1 1 1 "ALU" :gcc-md))
   (:shift (:x 1 1 1 "ALU" :gcc-md))
   (:mul (:x 3 1 1 "MUL" :gcc-md))
   (:mulh (:x 4 2 1 "MUL" :gcc-md))
   (:div32 (:x 34 34 1 "DIV" :gcc-md))
   (:div64 (:x 72 68 32 "DIV" :gcc-rtx))
   (:select (:x 1 1 1 "ALU" :gcc-md))
   (:setcc (:x 1 1 1 "ALU" :gcc-md))
   (:carry (:x 1 1 1 "ALU" :gcc-md))
   (:bitcnt (:x 1 1 1 "ALU" :gcc-md))
   (:bitmanip (:x 1 1 1 "ALU" :gcc-md))
   (:bitdeposit (:x 2 1 1 "ALU" :gcc-est))
   (:branch (:x 2 1 1 "BR" :gcc-md))
   (:load (:x 2 1 1 "LSU" :gcc-md))
   (:store (:x 1 1 1 "LSU" :gcc-md))
   (:atomic (:x 6 4 2 "LSU" :gcc-est))
   (:fence (:x 6 6 1 "LSU" :gcc-est))
   (:pause (:x 4 4 1 "ALU" :gcc-est))
   (:timestamp (:x 4 2 1 "ALU" :gcc-est))
   (:crc (:x 6 4 3 "ALU" :gcc-est))
   (:libm (:x 36 28 24 "" :gcc-est))
   (:fadd (:x 4 1 1 "FPU" :gcc-md))
   (:fmul (:x 4 1 1 "FPU" :gcc-md))
   (:fma (:x 4 1 1 "FPU" :gcc-md))
   (:fdiv32 (:x 15 14 1 "FPU" :gcc-md))
   (:fdiv64 (:x 28 26 1 "FPU" :gcc-md))
   (:fsqrt32 (:x 15 14 1 "FPU" :gcc-md))
   (:fsqrt64 (:x 28 26 1 "FPU" :gcc-md))
   (:frcp (:x 4 1 1 "FPU" :gcc-est))
   (:fround (:x 4 1 1 "FPU" :gcc-md))
   (:fminmax (:x 3 1 1 "FPU" :gcc-md))
   (:fcmp (:x 2 1 1 "FPU" :gcc-md))
   (:fcvt (:x 4 1 1 "FPU" :gcc-md))
   (:cvt-i2f (:x 4 1 1 "FPU" :gcc-md))
   (:cvt-f2i (:x 4 1 1 "FPU" :gcc-md))
   (:mov-f2i (:x 2 1 1 "FPU" :gcc-md))
   (:mov-i2f (:x 2 1 1 "FPU" :gcc-md))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun nds-insn-cost (insn &optional (model 'nds32-n13-gcc))
    "-> the cost entry of NDS32 instruction INSN under MODEL (default NDS32-N13-GCC)."
    (let ((i (if (symbolp insn)
                 (or (find insn (isa-insn-list 'nds32) :key #'insn-name)
                     (find insn (isa-insn-list 'nds16) :key #'insn-name))
                 insn)))
      (when (and i (insn-body i))
        (cost-sem-entry (insn-body i) model nil i))))

  (defun nds-insn-cost-units (insn &optional (model 'nds32-n13-gcc))
    "-> the matcher cost units of NDS32 instruction INSN under MODEL."
    (cost-units (nds-insn-cost insn model))))
