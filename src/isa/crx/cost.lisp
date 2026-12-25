;;;; cost.lisp - National Semiconductor CompactRISC CRX/CR16C GCC-derived cost models and pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Historical GCC 4.6 gcc/config/crx/ and GCC 12 gcc/config/cr16/ [GCC16]
;;;; *(unverified)* cost models for National Semiconductor CompactRISC CRX/CR16C.

(in-package :isa.crx)

(defmacro def-crx-gcc-models ((&key base-props base-rows soft-div soft-float) &body specs)
  `(progn
     ,@(loop for (name defaultp gcc-cpu arch features doc delta-props delta-rows . extra) in specs
             for props = (let ((out (copy-list base-props)))
                           (loop for (k v) on (list* :priority :gcc :gcc-cpu gcc-cpu :arch arch
                                                     :isa-features features delta-props)
                                 by #'cddr
                                 do (setf (getf out k) v))
                           out)
             for sd = (if (member :soft-div extra) (getf extra :soft-div) soft-div)
             for sf = (if (member :soft-float extra) (getf extra :soft-float) soft-float)
             collect `(defarchcost ,name :isa :crx :default ,defaultp
                        :doc ,doc
                        :props ,props
                        ,@(when sd `(:soft-div ,sd))
                        ,@(when sf `(:soft-float ,sf))
                        :rows ,(append base-rows delta-rows)))))

(def-crx-gcc-models
    (:base-props (:gcc-backend "crx" :gcc-version "4.6" :word-bits 32 :gpr-regs 16 :vector-regs 0
                  :dispatch 1 :issue-width 1 :pipeline :in-order-5stage
                  :load-use-latency 2 :taken-branch-penalty 1 :mispredict 1
                  :has-hw-mul t :has-hw-div nil :has-fpu nil :soft-float t
                  :ports ("ALU" "MAC" "LSU" "BR"))
     :soft-div (95 280)
     :soft-float (35 28 85 240 95 260 28 16)
     :base-rows
     (((:alu :shift :select :setcc :carry :bitcnt :bitmanip :fence :mov-f2i :mov-i2f) 1 1 "ALU")
      (:bitdeposit 3 3 3 "ALU") (:pause 2 2 "ALU") (:crc 14 14 10 :libgcc)
      ((:mul :mulh) 3 1 "MAC") (:branch 2 1 "BR")
      ((:load :timestamp) 2 1 "LSU") (:store 1 1 "LSU") (:atomic 3 3 "LSU")))
  ;; Primary default CRX GCC model (unchanged costs)
  (crx-gcc t "crx" "crx" (:crx :32bit :mac :cmov)
   "National Semiconductor CompactRISC CRX 32-bit historical GCC 4.6 cost model [GCC16] *(unverified)*"
   () ())
  (cr16c-gcc nil "cr16c" "cr16c" (:cr16 :cr16c :16bit :24bit-addr :mac)
   "National Semiconductor CompactRISC CR16C 16-bit/24-bit-addr historical GCC 12 cost model [GCC16] *(unverified)*"
   (:gcc-backend "cr16" :gcc-version "12" :word-bits 16 :addr-bits 24 :pipeline :in-order-3stage)
   ((:mul 4 2 "MAC") (:mulh 6 4 "MAC") ((:load :store) 2 2 "LSU"))
   :soft-div (160 520)
   :soft-float (55 48 150 480 165 510 46 22)))

(def-isa-cost-accessors crx :isas crx :default-model crx-gcc)
