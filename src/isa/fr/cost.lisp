;;;; cost.lisp - Fujitsu FR / FR30 / FR60 GCC-derived CPU cost models and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Fujitsu FR30 and FR60 5-stage 32-bit RISC cost models from GCC
;;;; gcc/config/fr30/fr30.cc and fr30.md [GCC16] *(unverified)*.

(in-package :isa.fr)

(defmacro def-fr-gcc-models ((&key base-props base-rows soft-float) &body specs)
  `(progn
     ,@(loop for (name defaultp gcc-cpu arch features doc delta-props delta-rows) in specs
             for props = (let ((out (copy-list base-props)))
                           (loop for (k v) on (list* :priority :gcc :gcc-cpu gcc-cpu :arch arch
                                                     :isa-features features delta-props)
                                 by #'cddr
                                 do (setf (getf out k) v))
                           out)
             collect `(defarchcost ,name :isa :fr :default ,defaultp
                        :doc ,doc
                        :props ,props
                        :soft-float ,soft-float
                        :rows ,(append base-rows delta-rows)))))

(def-fr-gcc-models
    (:base-props (:source "GCC gcc/config/fr30/fr30.cc, fr30.md [GCC16]"
                  :dispatch 1 :gpr-regs 16 :load-use-latency 2 :mispredict 2 :taken-branch-penalty 1
                  :ports ("ALU" "MEM" "MUL" "BR"))
     :soft-float (30 36 68 120 72 130 24 14)
     :base-rows
     (((:alu :shift :select :setcc :carry :mov-f2i :mov-i2f) 1 1 "ALU")
      (:bitmanip 2 2 "ALU") (:bitdeposit 4 4 4 "ALU") (:timestamp 4 4 "ALU")
      (:bitcnt 10 10 10 "ALU" :gcc-soft) (:crc 10 10 8 "ALU" :gcc-soft)
      (:mul 5 5 "MUL") (:mulh 3 3 "MUL") (:div32 36 36 35 "ALU") (:div64 84 84 64 :gcc-soft)
      (:branch 2 1 "BR") (:load 2 1 "MEM") (:store 1 1 "MEM")
      (:atomic 4 4 "MEM") (:fence 2 2 "MEM") (:pause 4 4)))
  ;; Primary default FR GCC model (unchanged costs)
  (fr-gcc t "fr30" "fr30" (:fr30 :delay-slot :mul :step-div)
   "Fujitsu FR30/FR60 32-bit RISC cost model from GCC fr30.cc and fr30.md [GCC16] *(unverified)*" () ())
  (fr30-gcc nil "fr30" "fr30" (:fr30 :delay-slot :mul :step-div)
   "Fujitsu FR30 5-stage 32-bit RISC GCC cost model [GCC16] *(unverified)*" () ())
  (fr60-gcc nil "fr60" "fr60" (:fr30 :fr60 :delay-slot :fast-mul :step-div :harvard-bus)
   "Fujitsu FR60 (MB91460) enhanced 5-stage Harvard 32-bit RISC GCC cost model [GCC16] *(unverified)*"
   () ((:mul 3 3 "MUL") (:mulh 2 2 "MUL") (:branch 1 1 "BR") (:bitmanip 1 1 "ALU"))))

(def-isa-cost-accessors fr :isas fr :default-model fr-gcc)
