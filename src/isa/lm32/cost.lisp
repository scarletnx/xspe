;;;; cost.lisp - LatticeMico32 GCC-derived CPU cost models and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; LatticeMico32 (lm32-nomul / lm32-full) 6-stage FPGA soft-core RISC cost
;;;; models from GCC gcc/config/lm32/lm32.cc and lm32.md [GCC16] *(unverified)*.

(in-package :isa.lm32)

(defmacro def-lm32-gcc-models ((&key base-props base-rows div-rows soft-float) &body specs)
  `(progn
     ,@(loop for (name defaultp gcc-cpu arch features doc hw-div-p delta-props delta-rows . extra) in specs
             for props = (let ((out (copy-list base-props)))
                           (loop for (k v) on (list* :priority :gcc :gcc-cpu gcc-cpu :arch arch
                                                     :isa-features features delta-props)
                                 by #'cddr
                                 do (setf (getf out k) v))
                           out)
             for sd = (getf extra :soft-div)
             for sf = (if (member :soft-float extra) (getf extra :soft-float) soft-float)
             for rows = (append base-rows (when hw-div-p div-rows) delta-rows)
             collect `(defarchcost ,name :isa :lm32 :default ,defaultp
                        :doc ,doc
                        :props ,props
                        ,@(when sd `(:soft-div ,sd))
                        ,@(when sf `(:soft-float ,sf))
                        :rows ,rows))))

(def-lm32-gcc-models
    (:base-props (:source "GCC gcc/config/lm32/lm32.cc, lm32.md [GCC16]"
                  :dispatch 1 :gpr-regs 32 :load-use-latency 3 :mispredict 4 :taken-branch-penalty 3
                  :ports ("ALU" "MEM" "MUL" "DIV" "BR"))
     :soft-float (32 36 68 120 72 130 24 14)
     :base-rows
     (((:alu :shift :select :setcc :bitmanip :timestamp :mov-f2i :mov-i2f) 1 1 "ALU")
      (:carry 2 2 2 "ALU") (:bitdeposit 4 4 4 "ALU")
      (:bitcnt 10 10 10 "ALU" :gcc-soft) (:crc 10 10 8 "ALU" :gcc-soft)
      (:mul 3 1 "MUL") (:mulh 12 10 8 "MUL" :gcc-soft)
      (:branch 1 1 "BR") (:load 3 1 "MEM") (:store 1 1 "MEM")
      (:atomic 4 4 2 "MEM") (:fence 4 4 "MEM") (:pause 4 4))
     :div-rows
     ((:div32 34 34 "DIV") (:div64 76 76 60 :gcc-soft)))
  ;; Primary default LM32 GCC model (unchanged costs)
  (lm32-gcc t "lm32-full" "lm32" (:base :mul :div :barrel :signext :user)
   "LatticeMico32 6-stage soft-core RISC cost model from GCC lm32.cc and lm32.md [GCC16] *(unverified)*"
   t () ())
  (lm32-nomul-gcc nil "lm32-nomul" "lm32" (:base :no-mul :no-div :no-barrel)
   "LatticeMico32 minimal FPGA soft-core (no HW mul/div/barrel shift) GCC cost model [GCC16] *(unverified)*"
   nil (:has-hw-mul nil :has-hw-div nil :ports ("ALU" "MEM" "BR"))
   ((:shift 8 8 8 "ALU") (:mul 36 36 28 :libgcc) (:mulh 54 54 40 :libgcc))
   :soft-div (68 150) :soft-float (44 52 110 220 120 240 34 20))
  (lm32-full-gcc nil "lm32-full" "lm32" (:base :mul :div :barrel :signext :user)
   "LatticeMico32 full FPGA soft-core (HW mul/div/barrel/signext) GCC cost model [GCC16] *(unverified)*"
   t (:has-hw-mul t :has-hw-div t) ()))

(def-isa-cost-accessors lm32 :isas lm32 :default-model lm32-gcc)
