;;;; cost.lisp - Altera/Intel Nios II/f GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Altera/Intel Nios II/f 6-stage RISC soft-core cost model from GCC
;;;; gcc/config/nios2/nios2.cc and nios2.md (GCC 14 / [GCC16] *(unverified)*).

(in-package :isa.nios2)

(defarchcost nios2-f-gcc :isa :nios2 :src :gcc-md
  :doc "Altera/Intel Nios II/f 6-stage RISC soft-core cost model derived from GCC nios2.cc/nios2.md (GCC 14 / [GCC16] *(unverified)*)"
  :props (:source "gcc/config/nios2/nios2.cc, nios2.md"
          :issue-width 1 :in-order t :pipeline-stages 6
          :ports ("ALU" "MUL" "DIV" "LSU" "BR"))
  :soft-float (16 18 36 64 40 72 14 10 "ALU")
  :rows
  (((:alu :shift :setcc :bitmanip :mov-f2i :mov-i2f) 1 1 "ALU") (:bitdeposit 2 1 "ALU")
   (:select 2 1 "ALU" :gcc-est) (:carry 2 2 2 "ALU" :gcc-est) (:bitcnt 4 3 3 "ALU" :gcc-est)
   (:pause 1 1 "ALU" :gcc-est) (:timestamp 4 2 "ALU" :gcc-est) (:crc 8 6 4 "ALU" :gcc-est)
   (:mul 3 1 "MUL") (:mulh 4 1 "MUL") (:div32 35 35 "DIV") (:div64 76 72 36 "DIV" :gcc-rtx)
   (:branch 2 1 "BR") (:load 2 1 "LSU") (:store 1 1 "LSU")
   (:atomic 6 4 2 "LSU" :gcc-est) (:fence 6 6 "LSU" :gcc-est)))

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
