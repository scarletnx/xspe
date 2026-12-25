;;;; cost.lisp - Sunplus S+core GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declarative cycle-cost model derived from historical GCC 4.9
;;;; gcc/config/score/score.c, score7.c and score.md (S+core removed in GCC 5
;;;; *(unverified)*): Sunplus S+core 7 32-bit in-order RISC+DSP pipeline with
;;;; 16/32-bit mixed encodings, 16+16 PCE pairs, 3-cycle Custom Engine multiply
;;;; (CEH:CEL), iterative 34-cycle divide, and soft-float libcall FP costs.
;;;; Registered via DEFARCHCOST so the build's *COST-CPU* is never modified.

(in-package :isa.score)

(defarchcost score7-gcc :isa :score :unit :cycle
  :doc "Sunplus S+core 7 32-bit RISC+DSP cost model derived from historical GCC 4.9 score.c/score.md (*(unverified)*)"
  :props (:source "gcc/config/score/score.c, score7.c, score.md (GCC 4.9)"
          :issue-width 1
          :in-order t
          :pipeline-stages 7
          :ports ("ALU" "CE" "LSU" "BR"))
  :rows
  ((:alu (:x 1 1 1 "ALU" :gcc-md))
   (:shift (:x 1 1 1 "ALU" :gcc-md))
   (:mul (:x 3 2 1 "CE" :gcc-md))
   (:mulh (:x 4 2 1 "CE" :gcc-md))
   (:div32 (:x 34 34 1 "CE" :gcc-md))
   (:div64 (:x 76 72 36 "CE" :gcc-rtx))
   (:select (:x 2 1 1 "ALU" :gcc-est))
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
   (:pause (:x 1 1 1 "ALU" :gcc-est))
   (:timestamp (:x 4 2 1 "ALU" :gcc-est))
   (:crc (:x 8 6 4 "ALU" :gcc-est))
   (:libm (:x 42 34 26 "" :gcc-est))
   ;; S+core uses software floating-point libcalls in GCC
   (:fadd (:x 18 16 12 "ALU" :gcc-rtx))
   (:fmul (:x 20 18 14 "CE" :gcc-rtx))
   (:fma (:x 36 32 24 "CE" :gcc-rtx))
   (:fdiv32 (:x 40 36 26 "CE" :gcc-rtx))
   (:fdiv64 (:x 72 64 46 "CE" :gcc-rtx))
   (:fsqrt32 (:x 44 40 28 "CE" :gcc-rtx))
   (:fsqrt64 (:x 78 70 50 "CE" :gcc-rtx))
   (:frcp (:x 32 28 20 "CE" :gcc-est))
   (:fround (:x 14 12 10 "ALU" :gcc-est))
   (:fminmax (:x 12 10 8 "ALU" :gcc-est))
   (:fcmp (:x 10 8 6 "ALU" :gcc-rtx))
   (:fcvt (:x 18 16 12 "ALU" :gcc-rtx))
   (:cvt-i2f (:x 14 12 10 "ALU" :gcc-rtx))
   (:cvt-f2i (:x 14 12 10 "ALU" :gcc-rtx))
   (:mov-f2i (:x 1 1 1 "ALU" :gcc-md))
   (:mov-i2f (:x 1 1 1 "ALU" :gcc-md))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun score-insn-cost (insn &optional (isa 'score32) (model 'score7-gcc))
    "-> the cost-entry of S+core instruction INSN under MODEL (default SCORE7-GCC)."
    (let ((i (if (symbolp insn) (find-insn isa insn) insn)))
      (when (and i (insn-body i))
        (cost-sem-entry (insn-body i) model isa i))))

  (defun score-insn-cost-units (insn &optional (isa 'score32) (model 'score7-gcc))
    "-> the matcher cost units of S+core instruction INSN under MODEL."
    (cost-units (score-insn-cost insn isa model))))
