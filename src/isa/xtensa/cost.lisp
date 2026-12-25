;;;; cost.lisp - Tensilica Xtensa LX6/LX7 GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declarative cycle-cost model derived from GCC gcc/config/xtensa/xtensa.cc
;;;; and xtensa.md ([GCC16] *(unverified)*): Tensilica Xtensa LX6/LX7 5-7 stage
;;;; single-issue in-order 32-bit RISC pipeline with 1-cycle ALU/shift/CMOV/NSA,
;;;; 2-cycle load-use latency, 2-cycle pipelined 16/32-bit MUL, iterative DIV32,
;;;; S32C1I atomic, and 4-cycle single-precision FPU with pipelined MADD.S.
;;;; Registered via DEFARCHCOST so the build's *COST-CPU* is never modified.

(in-package :isa.xtensa)

(defarchcost xtensa-lx6-gcc :isa :xtensa :unit :cycle
  :doc "Tensilica Xtensa LX6/LX7 5-7 stage RISC cost model derived from GCC xtensa.cc/xtensa.md ([GCC16] *(unverified)*)"
  :props (:source "gcc/config/xtensa/xtensa.cc, xtensa.md"
          :issue-width 1
          :in-order t
          :pipeline-stages 5
          :ports ("ALU" "MUL" "DIV" "LSU" "BR" "FPU"))
  :rows
  ((:alu (:x 1 1 1 "ALU" :gcc-md))
   (:shift (:x 1 1 1 "ALU" :gcc-md))
   (:mul (:x 2 1 1 "MUL" :gcc-md))
   (:mulh (:x 3 1 1 "MUL" :gcc-md))
   (:div32 (:x 32 32 1 "DIV" :gcc-md))
   (:div64 (:x 68 64 48 "DIV" :gcc-rtx))
   (:select (:x 1 1 1 "ALU" :gcc-md))
   (:setcc (:x 1 1 1 "ALU" :gcc-md))
   (:carry (:x 2 1 1 "ALU" :gcc-est))
   (:bitcnt (:x 1 1 1 "ALU" :gcc-md))
   (:bitmanip (:x 1 1 1 "ALU" :gcc-md))
   (:bitdeposit (:x 2 2 2 "ALU" :gcc-est))
   (:branch (:x 2 1 1 "BR" :gcc-md))
   (:load (:x 2 1 1 "LSU" :gcc-md))
   (:store (:x 1 1 1 "LSU" :gcc-md))
   (:atomic (:x 6 4 1 "LSU" :gcc-est))
   (:fence (:x 5 5 1 "LSU" :gcc-md))
   (:pause (:x 1 1 1 "ALU" :gcc-est))
   (:timestamp (:x 2 1 1 "ALU" :gcc-md))
   (:crc (:x 8 6 4 "ALU" :gcc-est))
   (:libm (:x 38 30 24 "" :gcc-est))
   ;; Xtensa Single-Precision Floating-Point Coprocessor (LX6/LX7) & iterative div/sqrt
   (:fadd (:x 4 1 1 "FPU" :gcc-md))
   (:fmul (:x 4 1 1 "FPU" :gcc-md))
   (:fma (:x 4 1 1 "FPU" :gcc-md))
   (:fdiv32 (:x 16 12 8 "FPU" :gcc-rtx))
   (:fdiv64 (:x 32 24 14 "FPU" :gcc-rtx))
   (:fsqrt32 (:x 18 14 9 "FPU" :gcc-rtx))
   (:fsqrt64 (:x 36 28 16 "FPU" :gcc-rtx))
   (:frcp (:x 2 1 1 "FPU" :gcc-md))
   (:fround (:x 3 1 1 "FPU" :gcc-md))
   (:fminmax (:x 3 1 1 "FPU" :gcc-est))
   (:fcmp (:x 2 1 1 "FPU" :gcc-md))
   (:fcvt (:x 3 1 1 "FPU" :gcc-md))
   (:cvt-i2f (:x 3 1 1 "FPU" :gcc-md))
   (:cvt-f2i (:x 3 1 1 "FPU" :gcc-md))
   (:mov-f2i (:x 2 1 1 "FPU" :gcc-md))
   (:mov-i2f (:x 2 1 1 "FPU" :gcc-md))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun xtensa-insn-cost (insn &optional (model 'xtensa-lx6-gcc))
    "-> the cost entry of Xtensa instruction INSN under MODEL (default XTENSA-LX6-GCC)."
    (let ((i (if (symbolp insn) (find-insn 'xtensa insn) insn)))
      (when (and i (insn-body i))
        (cost-sem-entry (insn-body i) model 'xtensa i))))

  (defun xtensa-insn-cost-units (insn &optional (model 'xtensa-lx6-gcc))
    "-> the matcher cost units of Xtensa instruction INSN under MODEL."
    (let ((e (xtensa-insn-cost insn model)))
      (and e (cost-units e)))))
