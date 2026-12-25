;;;; cost.lisp - NEC V810/V850 GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declarative cycle-cost model derived from GCC gcc/config/v850/v850.cc and
;;;; v850.md ([GCC16] *(unverified)*): NEC V810/V850 5-stage single-issue
;;;; in-order 32-bit RISC pipeline (1-cycle ALU/shift, 3-cycle load latency,
;;;; 4-cycle pipelined multiply, 36-cycle iterative divider, 3-cycle taken
;;;; branch, CAXI atomic, and single-precision FPU).
;;;; Registered via DEFARCHCOST so the build's *COST-CPU* is never modified.

(in-package :isa.v810)

(defarchcost v850-gcc :isa :v810 :unit :cycle
  :doc "NEC V810/V850 5-stage pipelined 32-bit RISC cost model derived from GCC v850.cc/v850.md ([GCC16] *(unverified)*)"
  :props (:source "gcc/config/v850/v850.cc, v850.md"
          :issue-width 1
          :in-order t
          :pipeline-stages 5
          :ports ("ALU" "MUL" "DIV" "LSU" "BR" "FPU"))
  :rows
  ((:alu (:x 1 1 1 "ALU" :gcc-md))
   (:shift (:x 1 1 1 "ALU" :gcc-md))
   (:mul (:x 4 2 1 "MUL" :gcc-md))
   (:mulh (:x 5 2 1 "MUL" :gcc-md))
   (:div32 (:x 36 36 1 "DIV" :gcc-md))
   (:div64 (:x 76 72 48 "DIV" :gcc-rtx))
   (:select (:x 2 1 1 "ALU" :gcc-md))
   (:setcc (:x 1 1 1 "ALU" :gcc-md))
   (:carry (:x 1 1 1 "ALU" :gcc-md))
   (:bitcnt (:x 2 1 1 "ALU" :gcc-md))
   (:bitmanip (:x 1 1 1 "ALU" :gcc-md))
   (:bitdeposit (:x 2 2 2 "ALU" :gcc-est))
   (:branch (:x 3 1 1 "BR" :gcc-md))
   (:load (:x 3 1 1 "LSU" :gcc-md))
   (:store (:x 1 1 1 "LSU" :gcc-md))
   (:atomic (:x 12 12 1 "LSU" :gcc-est))
   (:fence (:x 6 6 1 "LSU" :gcc-est))
   (:pause (:x 1 1 1 "ALU" :gcc-est))
   (:timestamp (:x 4 2 1 "ALU" :gcc-est))
   (:crc (:x 8 6 4 "ALU" :gcc-est))
   (:libm (:x 42 34 26 "" :gcc-est))
   (:fadd (:x 5 2 1 "FPU" :gcc-md))
   (:fmul (:x 5 2 1 "FPU" :gcc-md))
   (:fma (:x 9 3 2 "FPU" :gcc-est))
   (:fdiv32 (:x 18 16 1 "FPU" :gcc-md))
   (:fdiv64 (:x 36 32 16 "FPU" :gcc-rtx))
   (:fsqrt32 (:x 20 18 1 "FPU" :gcc-md))
   (:fsqrt64 (:x 40 36 18 "FPU" :gcc-rtx))
   (:frcp (:x 12 10 1 "FPU" :gcc-est))
   (:fround (:x 5 2 1 "FPU" :gcc-md))
   (:fminmax (:x 4 2 1 "FPU" :gcc-est))
   (:fcmp (:x 3 1 1 "FPU" :gcc-md))
   (:fcvt (:x 5 2 1 "FPU" :gcc-md))
   (:cvt-i2f (:x 5 2 1 "FPU" :gcc-md))
   (:cvt-f2i (:x 5 2 1 "FPU" :gcc-md))
   (:mov-f2i (:x 1 1 1 "ALU" :gcc-md))
   (:mov-i2f (:x 1 1 1 "ALU" :gcc-md))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun v810-insn-cost (insn &optional (model 'v850-gcc))
    "-> the cost entry of NEC V810 instruction INSN under MODEL (default V850-GCC)."
    (let ((i (if (symbolp insn) (find-insn 'v810 insn) insn)))
      (when (and i (insn-body i))
        (cost-sem-entry (insn-body i) model 'v810 i))))

  (defun v810-insn-cost-units (insn &optional (model 'v850-gcc))
    "-> the matcher cost units of NEC V810 instruction INSN under MODEL."
    (cost-units (v810-insn-cost insn model))))
