;;;; cost.lisp - Sanyo Xstormy16 GCC-derived CPU cost models and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Sanyo Xstormy16 16-bit RISC MCU cost model from GCC
;;;; gcc/config/stormy16/stormy16.cc and stormy16.md [GCC16] *(unverified)*.

(in-package :isa.xstormy16)

(defmacro def-xstormy16-gcc-models ((&key base-props base-rows soft-float) &body specs)
  `(progn
     ,@(loop for (name defaultp gcc-cpu arch features doc delta-props delta-rows) in specs
             for props = (let ((out (copy-list base-props)))
                           (loop for (k v) on (list* :priority :gcc :gcc-cpu gcc-cpu :arch arch
                                                     :isa-features features delta-props)
                                 by #'cddr
                                 do (setf (getf out k) v))
                           out)
             collect `(defarchcost ,name :isa :xstormy16 :default ,defaultp
                        :doc ,doc
                        :props ,props
                        :soft-float ,soft-float
                        :rows ,(append base-rows delta-rows)))))

(def-xstormy16-gcc-models
    (:base-props (:gcc-backend "stormy16" :word-bits 16 :gpr-regs 16 :vector-regs 0
                  :dispatch 1 :issue-width 1 :pipeline :in-order
                  :load-use-latency 2 :taken-branch-penalty 1 :mispredict 1
                  :has-hw-mul t :has-hw-div t :has-fpu nil :soft-float t
                  :ports ("ALU" "MUL" "DIV" "LSU" "BR"))
     :soft-float (75 65 220 780 240 820 65 26)
     :base-rows
     (((:alu :shift :carry :bitmanip :fence) 1 1 "ALU")
      (:select 3 3 2 "ALU") ((:setcc :mov-f2i :mov-i2f) 2 2 2 "ALU")
      (:pause 2 2 "ALU") (:bitdeposit 10 10 6 "ALU")
      ((:mul :mulh) 4 4 "MUL") (:div32 18 18 "DIV") (:div64 480 480 85 :libgcc)
      (:branch 2 2 "BR") ((:load :store :timestamp) 2 2 "LSU") (:atomic 3 3 "LSU")
      (:bitcnt 20 20 12 :libgcc) (:crc 18 18 12 :libgcc)))
  ;; Primary default Xstormy16 GCC model (sole GCC stormy16 target, unchanged costs)
  (xstormy16-gcc t "xstormy16" "xstormy16" (:xstormy16 :16bit :hw-mul :hw-div)
   "Sanyo Xstormy16 16-bit RISC MCU GCC cost model [GCC16] *(unverified)*" () ()))

(def-isa-cost-accessors xstormy16 :isas xstormy16 :default-model xstormy16-gcc)
