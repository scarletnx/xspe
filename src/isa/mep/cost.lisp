;;;; cost.lisp - Toshiba MeP GCC-derived CPU cost models and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Historical GCC 6 gcc/config/mep/ (mep.c, mep.md) [GCC16] *(unverified)*
;;;; cost models for Toshiba MeP-c1, MeP-c4 and MeP-h1 32-bit RISC cores.
;;;; MEP-INSN-COST-UNITS keeps GENERIC-CPU default with 16/32-bit fetch
;;;; tie-break for tests/golden/mep_m68k.out.

(in-package :isa.mep)

(defmacro def-mep-gcc-models ((&key base-props base-rows soft-float) &body specs)
  `(progn
     ,@(loop for (name defaultp gcc-cpu arch features doc delta-props delta-rows) in specs
             for props = (let ((out (copy-list base-props)))
                           (loop for (k v) on (list* :priority :gcc :gcc-cpu gcc-cpu :arch arch
                                                     :isa-features features delta-props)
                                 by #'cddr
                                 do (setf (getf out k) v))
                           out)
             collect `(defarchcost ,name :isa :mep :default ,defaultp
                        :doc ,doc
                        :props ,props
                        :soft-float ,soft-float
                        :rows ,(append base-rows delta-rows)))))

(def-mep-gcc-models
    (:base-props (:source "Historical GCC 6 gcc/config/mep/mep.c, mep.md"
                  :dispatch 1 :gpr-regs 16 :load-use-latency 2 :mispredict 3 :taken-branch-penalty 2
                  :ports ("ALU" "MEM" "MUL" "DIV" "BR"))
     :soft-float (30 36 68 120 72 130 24 14)
     :base-rows
     (((:alu :shift :select :setcc :carry :mov-f2i :mov-i2f) 1 1 "ALU")
      (:bitmanip 2 2 "ALU") (:bitdeposit 4 4 4 "ALU") (:timestamp 4 4 "ALU")
      (:bitcnt 10 10 10 "ALU" :gcc-soft) (:crc 10 10 8 "ALU" :gcc-soft)
      (:mul 3 1 "MUL") (:mulh 4 2 2 "MUL") (:div32 36 36 "DIV") (:div64 80 80 60 :gcc-soft)
      (:branch 1 1 "BR") (:load 2 1 "MEM") (:store 1 1 "MEM")
      (:atomic 4 4 "MEM") (:fence 3 3 "MEM") (:pause 4 4)))
  ;; Primary default MeP GCC model (unchanged costs)
  (mep-gcc t "mep-c4" "c4" (:mep :c4 :mul :div :repeat :erepeat :sat :clip :minmax :ave)
   "Toshiba MeP-c4 32-bit RISC cost model from historical GCC 6 mep.c and mep.md [GCC16] *(unverified)*"
   () ())
  (mep-c1-gcc nil "mep-c1" "c1" (:mep :c1 :mul :div :repeat)
   "Toshiba MeP-c1 5-stage 32-bit RISC GCC cost model [GCC16] *(unverified)*"
   (:load-use-latency 3)
   ((:load 3 1 "MEM") (:mul 4 2 "MUL") (:div32 38 38 "DIV") (:bitmanip 3 2 "ALU")))
  (mep-c4-gcc nil "mep-c4" "c4" (:mep :c4 :mul :div :repeat :erepeat :sat :clip :minmax :ave)
   "Toshiba MeP-c4 5-stage 32-bit RISC+DSP GCC cost model [GCC16] *(unverified)*" () ())
  (mep-h1-gcc nil "mep-h1" "h1" (:mep :h1 :mul :div :repeat :erepeat :sat :clip :minmax :ave :vliw-cop)
   "Toshiba MeP-h1 7-stage high-performance VLIW-capable RISC GCC cost model [GCC16] *(unverified)*"
   (:dispatch 2 :pipeline-stages 7 :mispredict 4)
   ((:alu 1 0.5 "ALU") (:bitmanip 1 1 "ALU") (:mul 2 1 "MUL") (:div32 34 34 "DIV"))))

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
