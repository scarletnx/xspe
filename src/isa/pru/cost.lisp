;;;; cost.lisp - TI PRU GCC-derived CPU cost models and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; TI PRU-ICSS (PRU v1/v2/v3) 32-bit deterministic real-time RISC cost models
;;;; from GCC gcc/config/pru/pru.cc and pru.md [GCC16] *(unverified)*.

(in-package :isa.pru)

(defmacro def-pru-gcc-models ((&key base-props base-rows soft-div soft-float) &body specs)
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
             collect `(defarchcost ,name :isa :pru :default ,defaultp
                        :doc ,doc
                        :props ,props
                        ,@(when sd `(:soft-div ,sd))
                        ,@(when sf `(:soft-float ,sf))
                        :rows ,(append base-rows delta-rows)))))

(def-pru-gcc-models
    (:base-props (:gcc-backend "pru" :word-bits 32 :gpr-regs 32 :vector-regs 0
                  :dispatch 1 :issue-width 1 :pipeline :deterministic-nonpipelined
                  :load-use-latency 2 :taken-branch-penalty 0 :mispredict 0
                  :has-hw-mul t :has-hw-div nil :has-fpu nil :soft-float t
                  :ports ("ALU" "MAC" "LSU" "XFR" "BR"))
     :soft-div (110 320)
     :soft-float (40 32 95 260 105 280 34 18)
     :base-rows
     (((:alu :shift :carry :bitcnt :bitmanip :fence :pause :mov-f2i :mov-i2f) 1 1 "ALU")
      ((:select :setcc) 2 2 2 "ALU") (:bitdeposit 3 3 3 "ALU") (:crc 16 16 12 :libgcc)
      (:mul 1 1 "MAC") (:mulh 2 2 2 "MAC") (:branch 1 1 "BR") (:atomic 1 1 "XFR")
      ((:load :store :timestamp) 2 2 "LSU")))
  ;; Primary default PRU GCC model (unchanged costs)
  (pru-gcc t "pru-v3" "pru-v3" (:pru :v3 :hw-mul :xfr :loop :mvi)
   "TI PRU-ICSS 32-bit deterministic real-time RISC GCC cost model [GCC16] *(unverified)*" () ())
  (pru-v1-gcc nil "pru-v1" "pru-v1" (:pru :v1 :no-mul :no-loop)
   "TI PRU Rev 1 deterministic 32-bit core (no HW MAC/LOOP) GCC cost model [GCC16] *(unverified)*"
   (:has-hw-mul nil :ports ("ALU" "LSU" "BR"))
   ((:mul 48 48 36 :libgcc) (:mulh 72 72 52 :libgcc) (:atomic 2 2 "LSU"))
   :soft-float (44 58 115 310 125 330 36 20))
  (pru-v2-gcc nil "pru-v2" "pru-v2" (:pru :v2 :hw-mul :xfr :no-loop)
   "TI PRU Rev 2 deterministic 32-bit core (XFR + HW MAC, no LOOP) GCC cost model [GCC16] *(unverified)*"
   () ())
  (pru-v3-gcc nil "pru-v3" "pru-v3" (:pru :v3 :hw-mul :xfr :loop :mvi)
   "TI PRU Rev 3 (PRU-ICSS, XFR + HW MAC + LOOP/ILOOP + MVI) GCC cost model [GCC16] *(unverified)*"
   (:has-hw-loop t) ((:bitdeposit 2 2 2 "ALU"))))

(def-isa-cost-accessors pru :isas pru :default-model pru-gcc :unit-offset 500)
