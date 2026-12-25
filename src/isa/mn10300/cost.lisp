;;;; cost.lisp - Panasonic MN10300/AM33/AM33-2/AM34 GCC-derived CPU cost models and pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Matsushita/Panasonic MN10300, AM33, AM33-2 and AM34 cost models from GCC
;;;; gcc/config/mn10300/mn10300.cc and mn10300.md [GCC16] *(unverified)*.
;;;; MN10300-INSN-COST keeps GENERIC-CPU default so tests/golden/mn10300_cost.out
;;;; stays stable; (ARCH-COST-MODEL :mn10300) returns MN10300-GCC.

(in-package :isa.mn10300)

(defmacro def-mn10300-gcc-models ((&key base-props base-rows fpu-rows) &body specs)
  `(progn
     ,@(loop for (name defaultp gcc-cpu arch features doc fpu-p delta-props delta-rows . extra) in specs
             for props = (let ((out (copy-list base-props)))
                           (loop for (k v) on (list* :priority :gcc :gcc-cpu gcc-cpu :arch arch
                                                     :isa-features features delta-props)
                                 by #'cddr
                                 do (setf (getf out k) v))
                           out)
             for sf = (getf extra :soft-float)
             for rows = (append base-rows (when fpu-p fpu-rows) delta-rows)
             collect `(defarchcost ,name :isa :mn10300 :default ,defaultp
                        :doc ,doc
                        :props ,props
                        ,@(when sf `(:soft-float ,sf))
                        :rows ,rows))))

(def-mn10300-gcc-models
    (:base-props (:source "GCC gcc/config/mn10300/mn10300.cc, mn10300.md [GCC16]"
                  :dispatch 2 :gpr-regs 16 :load-use-latency 2 :mispredict 4 :taken-branch-penalty 2
                  :ports ("ALU" "MEM" "MUL" "FPU" "BR"))
     :base-rows
     (((:alu :shift :select :setcc :carry :bitcnt :bitmanip) 1 1 "ALU")
      (:bitdeposit 3 3 3 "ALU") (:timestamp 4 4 "ALU") (:crc 10 8 8 "ALU" :gcc-soft)
      ((:mul :mulh) 3 1 "MUL") (:div32 38 38 "MUL") (:div64 84 84 64 :gcc-soft)
      (:branch 1 1 "BR") (:load 2 1 "MEM") (:store 1 1 "MEM")
      (:atomic 4 4 "MEM") (:fence 3 3 "MEM") (:pause 4 4))
     :fpu-rows
     ((:libm 44 36 22 :gcc-soft)
      ((:fadd :fmul :fround :fcvt :cvt-i2f :cvt-f2i) 4 1 "FPU") (:fma 5 1 "FPU") (:frcp 6 2 "FPU")
      (:fminmax 3 1 "FPU") (:fcmp 2 1 "FPU") ((:mov-f2i :mov-i2f) 2 1 "ALU FPU")
      (:fdiv32 16 16 "FPU") (:fdiv64 30 30 "FPU") (:fsqrt32 18 18 "FPU") (:fsqrt64 32 32 "FPU")))
  ;; Primary default MN10300 GCC model (unchanged costs)
  (mn10300-gcc t "mn10300" "mn10300" (:mn10300)
   "Panasonic AM33/AM33-2/MN10300 cost model from GCC mn10300.cc and mn10300.md [GCC16] *(unverified)*"
   t () ())
  (am33-gcc nil "am33" "am33" (:mn10300 :am33 :ext-regs :mac :no-fpu)
   "Panasonic AM33 (-mam33, MN103E extended regs + MAC, no FPU) GCC cost model [GCC16] *(unverified)*"
   nil (:dispatch 1 :mispredict 3 :ports ("ALU" "MEM" "MUL" "BR"))
   (((:mov-f2i :mov-i2f) 2 2 "ALU"))
   :soft-float (36 40 88 180 96 200 28 16))
  (am33-2-gcc nil "am33-2" "am33-2" (:mn10300 :am33 :am33-2 :ext-regs :mac :fpu-sp :fpu-dp)
   "Panasonic AM33-2 (-mam33-2, MN103E + IEEE 754 SP/DP FPU) GCC cost model [GCC16] *(unverified)*"
   t () ())
  (am34-gcc nil "am34" "am34" (:mn10300 :am33 :am33-2 :am34 :ext-regs :mac :fpu-sp :fpu-dp :dual-issue)
   "Panasonic AM34 (-mam34) dual-issue superscalar + FPU GCC cost model [GCC16] *(unverified)*"
   t (:dispatch 2 :mispredict 3)
   ((:alu 1 0.5 "ALU") ((:mul :mulh) 2 1 "MUL") (:div32 34 34 "MUL")
    ((:fadd :fmul) 3 1 "FPU") (:fma 4 1 "FPU") (:fdiv32 14 14 "FPU") (:fdiv64 26 26 "FPU"))))

(def-isa-cost-accessors mn10300 :models-fn mn-models :model-isa-fn mn-model-isa
  :default-model generic-cpu)
