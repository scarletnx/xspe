;;;; cost.lisp - Sunplus S+core GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Historical GCC 4.9 gcc/config/score/ (score.c, score7.c, score.md)
;;;; *(unverified)* cost model for the Sunplus S+core 7 32-bit RISC+DSP core.

(in-package :isa.score)

(defarchcost score7-gcc :isa :score :src :gcc-md
  :doc "Sunplus S+core 7 32-bit RISC+DSP cost model derived from historical GCC 4.9 score.c/score.md (*(unverified)*)"
  :props (:source "gcc/config/score/score.c, score7.c, score.md (GCC 4.9)"
          :issue-width 1 :in-order t :pipeline-stages 7
          :ports ("ALU" "CE" "LSU" "BR"))
  :soft-float (18 20 40 72 44 78 14 10 "CE")
  :rows
  (((:alu :shift :setcc :carry :bitcnt :bitmanip :mov-f2i :mov-i2f) 1 1 "ALU")
   ((:select :bitdeposit) 2 1 "ALU" :gcc-est) (:pause 1 1 "ALU" :gcc-est)
   (:timestamp 4 2 "ALU" :gcc-est) (:crc 8 6 4 "ALU" :gcc-est)
   (:mul 3 2 "CE") (:mulh 4 2 "CE") (:div32 34 34 "CE") (:div64 76 72 36 "CE" :gcc-rtx)
   (:branch 2 1 "BR") (:load 2 1 "LSU") (:store 1 1 "LSU")
   (:atomic 6 4 2 "LSU" :gcc-est) (:fence 6 6 "LSU" :gcc-est)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun score-insn-cost (insn &optional (isa 'score32) (model 'score7-gcc))
    "-> the cost-entry of S+core instruction INSN under MODEL (default SCORE7-GCC)."
    (let ((i (if (symbolp insn) (find-insn isa insn) insn)))
      (when (and i (insn-body i))
        (cost-sem-entry (insn-body i) model isa i))))

  (defun score-insn-cost-units (insn &optional (isa 'score32) (model 'score7-gcc))
    "-> the matcher cost units of S+core instruction INSN under MODEL."
    (cost-units (score-insn-cost insn isa model))))
