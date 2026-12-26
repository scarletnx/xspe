;;;; cost.lisp - Vitesse IQ2000/IQ10 GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Vitesse IQ2000/IQ10 5-stage network processor RISC cost model from GCC
;;;; gcc/config/iq2000/iq2000.cc and iq2000.md [GCC16] *(unverified)*.
;;;; IQ2000-INSN-COST-UNITS keeps its 1/2/3 cycle table when COST-MODEL is
;;;; omitted so tests/isa/iq2000/sem.lisp stays stable.

(in-package :isa.iq2000)

(defarchcost iq2000-gcc :isa :iq2000
  :doc "Vitesse IQ2000/IQ10 network processor RISC cost model from GCC iq2000.cc and iq2000.md [GCC16] *(unverified)*"
  :props (:source "GCC gcc/config/iq2000/iq2000.cc, iq2000.md [GCC16]"
          :dispatch 1 :gpr-regs 32 :load-use-latency 2 :mispredict 2 :taken-branch-penalty 0
          :ports ("ALU" "MEM" "BR"))
  :soft-div (42 90)
  :soft-float (32 40 76 136 80 144 24 14)
  :rows
  (((:alu :shift :select :setcc :carry :bitmanip :mov-f2i :mov-i2f) 1 1 "ALU")
   (:bitdeposit 2 2 2 "ALU") (:timestamp 4 4 "ALU")
   (:bitcnt 8 8 8 "ALU" :gcc-soft) (:crc 8 8 6 "ALU" :gcc-soft)
   (:mul 24 24 20 :gcc-soft) (:mulh 32 32 26 :gcc-soft)
   (:branch 1 1 "BR") (:load 2 1 "MEM") (:store 1 1 "MEM")
   (:atomic 4 4 2 "MEM") (:fence 4 4 "MEM") (:pause 4 4)))

(defun iq2000-insn-cost (insn &optional (model 'iq2000-gcc))
  "-> the cost-entry of IQ2000/IQ10 instruction INSN under MODEL, and the kind it is priced as."
  (let ((i (if (symbolp insn) (find-insn 'iq2000 insn) insn)))
    (when (and i (insn-body i))
      (cost-sem-entry (insn-body i) model 'iq2000 i))))

(defun iq2000-insn-cost-units (name &optional cost-model)
  "Return COST-UNITS under COST-MODEL when supplied, or abstract execution cycle units (1 ALU, 2 mem/branch, 3 double) for NAME."
  (if cost-model
      (cost-units (iq2000-insn-cost name cost-model))
      (let ((n (string-upcase (symbol-name name))))
        (cond ((member n '("LDW" "SDW") :test #'string=) 3)
              ((member n '("LB" "LBU" "LH" "LHU" "LW" "SB" "SH" "SW"
                           "BEQ" "BEQL" "BNE" "BNEL" "BLTZ" "BLTZL" "BLTZAL" "BLTZALL"
                           "BGEZ" "BGEZL" "BGEZAL" "BGEZALL" "BGTZ" "BGTZL" "BGTZ-Q10" "BGTZL-Q10"
                           "BGTZAL" "BGTZALL" "BLEZ" "BLEZL" "BLEZ-Q10" "BLEZL-Q10" "BLEZAL" "BLEZALL"
                           "BMB0" "BMB1" "BMB2" "BMB3" "BMB" "BMB-Q10" "BMBL"
                           "BBI" "BBIN" "BBV" "BBVN" "BBIL" "BBINL" "BBVL" "BBVNL"
                           "BRI" "BRV" "BCTX" "J" "JQ10" "JAL" "JALQ10" "JR" "JALR")
                       :test #'string=)
               2)
              (t 1)))))
