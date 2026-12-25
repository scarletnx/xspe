;;;; cost.lisp - Altera/Intel Nios II/f GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declarative cycle-cost model derived from GCC gcc/config/nios2/nios2.cc
;;;; and nios2.md (historical GCC 14 / [GCC16] *(unverified)*): Altera/Intel
;;;; Nios II/f 6-stage single-issue in-order 32-bit RISC soft-core with
;;;; hardware barrel shifter, 3-cycle hardware multiplier, iterative hardware
;;;; divider, dynamic branch prediction, and soft-float/FPH2 FP costs.
;;;; Registered via DEFARCHCOST so the build's *COST-CPU* is never modified.

(in-package :isa.nios2)

(defarchcost nios2-f-gcc :isa :nios2 :unit :cycle
  :doc "Altera/Intel Nios II/f 6-stage RISC soft-core cost model derived from GCC nios2.cc/nios2.md (GCC 14 / [GCC16] *(unverified)*)"
  :props (:source "gcc/config/nios2/nios2.cc, nios2.md"
          :issue-width 1
          :in-order t
          :pipeline-stages 6
          :ports ("ALU" "MUL" "DIV" "LSU" "BR"))
  :rows
  ((:alu (:x 1 1 1 "ALU" :gcc-md))
   (:shift (:x 1 1 1 "ALU" :gcc-md))
   (:mul (:x 3 1 1 "MUL" :gcc-md))
   (:mulh (:x 4 1 1 "MUL" :gcc-md))
   (:div32 (:x 35 35 1 "DIV" :gcc-md))
   (:div64 (:x 76 72 36 "DIV" :gcc-rtx))
   (:select (:x 2 1 1 "ALU" :gcc-est))
   (:setcc (:x 1 1 1 "ALU" :gcc-md))
   (:carry (:x 2 2 2 "ALU" :gcc-est))
   (:bitcnt (:x 4 3 3 "ALU" :gcc-est))
   (:bitmanip (:x 1 1 1 "ALU" :gcc-md))
   (:bitdeposit (:x 2 1 1 "ALU" :gcc-md))
   (:branch (:x 2 1 1 "BR" :gcc-md))
   (:load (:x 2 1 1 "LSU" :gcc-md))
   (:store (:x 1 1 1 "LSU" :gcc-md))
   (:atomic (:x 6 4 2 "LSU" :gcc-est))
   (:fence (:x 6 6 1 "LSU" :gcc-est))
   (:pause (:x 1 1 1 "ALU" :gcc-est))
   (:timestamp (:x 4 2 1 "ALU" :gcc-est))
   (:crc (:x 8 6 4 "ALU" :gcc-est))
   (:libm (:x 44 36 28 "" :gcc-est))
   ;; Base Nios II has no standard FPU (optional FPH2 custom instructions or soft-float)
   (:fadd (:x 16 14 10 "ALU" :gcc-rtx))
   (:fmul (:x 18 16 12 "ALU" :gcc-rtx))
   (:fma (:x 32 28 20 "ALU" :gcc-rtx))
   (:fdiv32 (:x 36 32 22 "ALU" :gcc-rtx))
   (:fdiv64 (:x 64 56 38 "ALU" :gcc-rtx))
   (:fsqrt32 (:x 40 36 24 "ALU" :gcc-rtx))
   (:fsqrt64 (:x 72 64 44 "ALU" :gcc-rtx))
   (:frcp (:x 28 24 16 "ALU" :gcc-est))
   (:fround (:x 14 12 8 "ALU" :gcc-est))
   (:fminmax (:x 12 10 8 "ALU" :gcc-est))
   (:fcmp (:x 10 8 6 "ALU" :gcc-rtx))
   (:fcvt (:x 16 14 10 "ALU" :gcc-rtx))
   (:cvt-i2f (:x 14 12 8 "ALU" :gcc-rtx))
   (:cvt-f2i (:x 14 12 8 "ALU" :gcc-rtx))
   (:mov-f2i (:x 1 1 1 "ALU" :gcc-md))
   (:mov-i2f (:x 1 1 1 "ALU" :gcc-md))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun nios2-find-insn (insn &optional isa)
    "Resolve INSN (an insn-info or symbol) in ISA or across loaded Nios II models."
    (cond ((insn-info-p insn) insn)
          (isa (find-insn isa insn))
          (t (loop for m in (reverse (nios2-models))
                   for i32 = (find insn (isa-insn-list (nios2-model-isa m 32)) :key #'insn-name)
                   for i16 = (and (nios2-model-prop m :cdx)
                                  (find insn (isa-insn-list (nios2-model-isa m 16)) :key #'insn-name))
                   when (or i32 i16) return (or i32 i16)))))

  (defun nios2-insn-cost (insn &optional (model 'nios2-f-gcc) isa)
    "-> the cost entry of Nios II instruction INSN under MODEL (default NIOS2-F-GCC)."
    (let ((i (nios2-find-insn insn isa)))
      (when (and i (insn-body i))
        (cost-sem-entry (insn-body i) model (insn-isa i) i))))

  (defun nios2-insn-cost-units (insn &optional (model 'nios2-f-gcc) isa)
    "-> the matcher cost units of Nios II instruction INSN under MODEL."
    (let ((e (nios2-insn-cost insn model isa)))
      (and e (cost-units e)))))
