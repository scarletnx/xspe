;;;; cost.lisp - OpenRISC 1000 GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declarative cycle-cost model derived from GCC gcc/config/or1k/or1k.cc and
;;;; or1k.md ([GCC16] *(unverified)*): OpenRISC 1000 (OR1200/mor1kx) 5-stage
;;;; single-issue in-order 32-bit RISC pipeline with 1 branch delay slot,
;;;; 3-cycle multiply, iterative hardware divider, 3-cycle load latency, and
;;;; ORFPX32/ORFPX64A32 floating-point unit.
;;;; Registered via DEFARCHCOST so the build's *COST-CPU* is never modified.

(in-package :isa.or1k)

(defarchcost or1k-gcc :isa :or1k :unit :cycle
  :doc "OpenRISC 1000 (OR1200/mor1kx) 32-bit RISC cost model derived from GCC or1k.cc/or1k.md ([GCC16] *(unverified)*)"
  :props (:source "gcc/config/or1k/or1k.cc, or1k.md"
          :issue-width 1
          :in-order t
          :pipeline-stages 5
          :branch-delay-slots 1
          :ports ("ALU" "MUL" "DIV" "LSU" "BR" "FPU"))
  :rows
  ((:alu (:x 1 1 1 "ALU" :gcc-md))
   (:shift (:x 1 1 1 "ALU" :gcc-md))
   (:mul (:x 3 1 1 "MUL" :gcc-md))
   (:mulh (:x 4 2 1 "MUL" :gcc-md))
   (:div32 (:x 33 33 1 "DIV" :gcc-md))
   (:div64 (:x 72 68 34 "DIV" :gcc-rtx))
   (:select (:x 1 1 1 "ALU" :gcc-md))
   (:setcc (:x 1 1 1 "ALU" :gcc-md))
   (:carry (:x 1 1 1 "ALU" :gcc-md))
   (:bitcnt (:x 1 1 1 "ALU" :gcc-md))
   (:bitmanip (:x 1 1 1 "ALU" :gcc-md))
   (:bitdeposit (:x 2 2 2 "ALU" :gcc-est))
   (:branch (:x 2 1 1 "BR" :gcc-md))
   (:load (:x 3 1 1 "LSU" :gcc-md))
   (:store (:x 1 1 1 "LSU" :gcc-md))
   (:atomic (:x 6 4 2 "LSU" :gcc-est))
   (:fence (:x 6 6 1 "LSU" :gcc-est))
   (:pause (:x 1 1 1 "ALU" :gcc-est))
   (:timestamp (:x 4 2 1 "ALU" :gcc-est))
   (:crc (:x 8 6 4 "ALU" :gcc-est))
   (:libm (:x 38 30 24 "" :gcc-est))
   (:fadd (:x 4 1 1 "FPU" :gcc-md))
   (:fmul (:x 5 1 1 "FPU" :gcc-md))
   (:fma (:x 6 2 1 "FPU" :gcc-md))
   (:fdiv32 (:x 17 16 1 "FPU" :gcc-md))
   (:fdiv64 (:x 29 28 1 "FPU" :gcc-md))
   (:fsqrt32 (:x 20 18 1 "FPU" :gcc-est))
   (:fsqrt64 (:x 34 32 1 "FPU" :gcc-est))
   (:frcp (:x 12 10 1 "FPU" :gcc-est))
   (:fround (:x 4 1 1 "FPU" :gcc-md))
   (:fminmax (:x 3 1 1 "FPU" :gcc-est))
   (:fcmp (:x 2 1 1 "FPU" :gcc-md))
   (:fcvt (:x 4 1 1 "FPU" :gcc-md))
   (:cvt-i2f (:x 4 1 1 "FPU" :gcc-md))
   (:cvt-f2i (:x 4 1 1 "FPU" :gcc-md))
   (:mov-f2i (:x 1 1 1 "ALU" :gcc-md))
   (:mov-i2f (:x 1 1 1 "ALU" :gcc-md))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun or1k-insn-cost (insn &optional (model 'or1k-gcc))
    "-> the cost entry of OpenRISC 1000 instruction INSN under MODEL (default OR1K-GCC)."
    (let ((i (if (symbolp insn) (find-insn 'or1k insn) insn)))
      (when (and i (insn-body i))
        (cost-sem-entry (insn-body i) model 'or1k i))))

  (defun or1k-insn-cost-units (insn &optional (model 'or1k-gcc))
    "-> the matcher cost units of OpenRISC 1000 instruction INSN under MODEL."
    (cost-units (or1k-insn-cost insn model))))
