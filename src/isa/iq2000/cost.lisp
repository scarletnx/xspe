;;;; cost.lisp - Vitesse IQ2000/IQ10 GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declarative cycle cost model for Vitesse IQ2000/IQ10 32-bit network
;;;; processor RISC derived from GCC's gcc/config/iq2000/iq2000.cc
;;;; (iq2000_rtx_costs) and gcc/config/iq2000/iq2000.md [GCC16] *(unverified)*:
;;;; single-issue 5-stage MIPS-derived pipeline, 1-cycle ALU/shift/bitmanip,
;;;; 2-cycle load, branch delay slot, soft multiply/divide/FP.
;;;;
;;;; Note: IQ2000-INSN-COST defaults to IQ2000-GCC; IQ2000-INSN-COST-UNITS
;;;; preserves its 1/2/3 abstract cycle-count table when COST-MODEL is omitted
;;;; so tests/isa/iq2000/sem.lisp stays stable, and delegates to COST-UNITS
;;;; when an explicit COST-MODEL is passed.
;;;;
;;;; Row format: (kind (:x latency reciprocal-throughput uops "ports" source)).
;;;; Sources: :gcc (GCC MD / rtx_costs), :gcc-soft (soft-FP / libcall).

(in-package :isa.iq2000)

(defarchcost iq2000-gcc :isa :iq2000 :unit :cycle
  :doc "Vitesse IQ2000/IQ10 network processor RISC cost model from GCC iq2000.cc and iq2000.md [GCC16] *(unverified)*"
  :props (:source "GCC gcc/config/iq2000/iq2000.cc, iq2000.md [GCC16]"
          :dispatch 1
          :gpr-regs 32
          :load-use-latency 2
          :mispredict 2
          :taken-branch-penalty 0
          :ports ("ALU" "MEM" "BR"))
  :rows
  ((:alu (:x 1 1 1 "ALU" :gcc))
   (:shift (:x 1 1 1 "ALU" :gcc))
   (:mul (:x 24 24 20 "" :gcc-soft))
   (:mulh (:x 32 32 26 "" :gcc-soft))
   (:div32 (:x 42 42 36 "" :gcc-soft))
   (:div64 (:x 90 90 70 "" :gcc-soft))
   (:select (:x 1 1 1 "ALU" :gcc))
   (:setcc (:x 1 1 1 "ALU" :gcc))
   (:carry (:x 1 1 1 "ALU" :gcc))
   (:bitcnt (:x 8 8 8 "ALU" :gcc-soft))
   (:bitmanip (:x 1 1 1 "ALU" :gcc))
   (:bitdeposit (:x 2 2 2 "ALU" :gcc))
   (:branch (:x 1 1 1 "BR" :gcc))
   (:load (:x 2 1 1 "MEM" :gcc))
   (:store (:x 1 1 1 "MEM" :gcc))
   (:atomic (:x 4 4 2 "MEM" :gcc))
   (:fence (:x 4 4 1 "MEM" :gcc))
   (:pause (:x 4 4 1 "" :gcc))
   (:timestamp (:x 4 4 1 "ALU" :gcc))
   (:crc (:x 8 8 6 "ALU" :gcc-soft))
   (:libm (:x 68 68 46 "" :gcc-soft))
   (:fadd (:x 32 32 26 "" :gcc-soft))
   (:fmul (:x 40 40 32 "" :gcc-soft))
   (:fma (:x 72 72 58 "" :gcc-soft))
   (:fdiv32 (:x 76 76 60 "" :gcc-soft))
   (:fdiv64 (:x 136 136 96 "" :gcc-soft))
   (:fsqrt32 (:x 80 80 62 "" :gcc-soft))
   (:fsqrt64 (:x 144 144 102 "" :gcc-soft))
   (:frcp (:x 72 72 56 "" :gcc-soft))
   (:fround (:x 28 28 22 "" :gcc-soft))
   (:fminmax (:x 16 16 12 "" :gcc-soft))
   (:fcmp (:x 14 14 10 "" :gcc-soft))
   (:fcvt (:x 28 28 22 "" :gcc-soft))
   (:cvt-i2f (:x 24 24 20 "" :gcc-soft))
   (:cvt-f2i (:x 24 24 20 "" :gcc-soft))
   (:mov-f2i (:x 1 1 1 "ALU" :gcc))
   (:mov-i2f (:x 1 1 1 "ALU" :gcc))))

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
