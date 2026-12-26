;;;; cost.lisp - Toshiba MeP GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Historical GCC 6 gcc/config/mep/ (mep.c, mep.md) *(unverified)* cost model
;;;; for the Toshiba MeP-c4 5-stage 32-bit RISC core. MEP-INSN-COST-UNITS keeps
;;;; GENERIC-CPU default with 16/32-bit fetch tie-break for tests/golden/mep_m68k.out.

(in-package :isa.mep)

(defarchcost mep-gcc :isa :mep
  :doc "Toshiba MeP-c4 32-bit RISC cost model from historical GCC 6 mep.c and mep.md *(unverified)*"
  :props (:source "Historical GCC 6 gcc/config/mep/mep.c, mep.md"
          :dispatch 1 :gpr-regs 16 :load-use-latency 2 :mispredict 3 :taken-branch-penalty 2
          :ports ("ALU" "MEM" "MUL" "DIV" "BR"))
  :soft-float (30 36 68 120 72 130 24 14)
  :rows
  (((:alu :shift :select :setcc :carry :mov-f2i :mov-i2f) 1 1 "ALU")
   (:bitmanip 2 2 "ALU") (:bitdeposit 4 4 4 "ALU") (:timestamp 4 4 "ALU")
   (:bitcnt 10 10 10 "ALU" :gcc-soft) (:crc 10 10 8 "ALU" :gcc-soft)
   (:mul 3 1 "MUL") (:mulh 4 2 2 "MUL") (:div32 36 36 "DIV") (:div64 80 80 60 :gcc-soft)
   (:branch 1 1 "BR") (:load 2 1 "MEM") (:store 1 1 "MEM")
   (:atomic 4 4 "MEM") (:fence 3 3 "MEM") (:pause 4 4)))

(defun mep-insn-cost (insn &optional (model 'mep-gcc))
  "Return the core cost-entry of MeP instruction INSN under MODEL."
  (let ((i (if (symbolp insn) (find-insn 'mep insn) insn)))
    (when (and i (insn-body i))
      (cost-sem-entry (insn-body i) model 'mep i))))

(defun mep-insn-cost-units (insn &optional (model 'generic-cpu))
  "Return integer cost units for MeP instruction INSN under MODEL, preferring 16-bit over 32-bit on ties."
  (let* ((name (if (symbolp insn) insn (insn-name insn)))
         (base (or (let ((e (mep-insn-cost insn model)))
                     (and e (cost-units e)))
                   1000))
         (fetch (if (= (mep-insn-len name) 4) 500 250)))
    (+ base fetch)))
