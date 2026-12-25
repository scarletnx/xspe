;;;; cost.lisp - TI MSP430 / MSP430X GCC-derived CPU cost models and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; TI MSP430/MSP430X/430Xv2 16-bit orthogonal MCU cost models from GCC
;;;; gcc/config/msp430/msp430.cc, msp430.md and msp430-devices.cc [GCC16] *(unverified)*.

(in-package :isa.msp430)

(defmacro def-msp430-gcc-models ((&key base-props base-rows soft-div soft-float) &body specs)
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
             collect `(defarchcost ,name :isa :msp430 :default ,defaultp
                        :doc ,doc
                        :props ,props
                        ,@(when sd `(:soft-div ,sd))
                        ,@(when sf `(:soft-float ,sf))
                        :rows ,(append base-rows delta-rows)))))

(def-msp430-gcc-models
    (:base-props (:gcc-backend "msp430" :word-bits 16 :gpr-regs 16 :vector-regs 0
                  :dispatch 1 :issue-width 1 :pipeline :in-order-nonpipelined
                  :load-use-latency 3 :taken-branch-penalty 1 :mispredict 1
                  :has-hw-mul :peripheral :has-hw-div nil :has-fpu nil :soft-float t
                  :ports ("ALU" "LSU" "BR"))
     :soft-div (260 900)
     :soft-float (90 100 300 950 320 1000 80 32)
     :base-rows
     (((:alu :shift :carry :bitmanip :fence :pause) 1 1 "ALU")
      (:select 3 3 2 "ALU") ((:setcc :mov-f2i :mov-i2f) 2 2 2 "ALU")
      (:mul 12 12 6 "LSU") (:mulh 16 16 8 "LSU") (:branch 2 2 "BR")
      ((:load :timestamp) 3 3 "LSU") ((:store :atomic) 4 4 "LSU")
      (:bitcnt 24 24 14 :libgcc) (:bitdeposit 28 28 16 :libgcc) (:crc 16 16 10 :libgcc)))
  ;; Primary default MSP430 GCC model (unchanged costs)
  (msp430-gcc t "msp430" "msp430" (:msp430 :16bit)
   "TI MSP430 / MSP430X 16-bit orthogonal MCU GCC cost model [GCC16] *(unverified)*" () ())
  (msp430x-gcc nil "msp430x" "msp430x" (:msp430 :msp430x :20bit-addr :multi-shift)
   "TI MSP430X 20-bit extended-address MCU GCC cost model [GCC16] *(unverified)*"
   (:addr-bits 20)
   ((:branch 3 3 "BR") (:bitdeposit 22 22 12 :libgcc)))
  (msp430-430xv2-gcc nil "430xv2" "430xv2" (:msp430 :msp430x :430xv2 :20bit-addr :multi-shift)
   "TI MSP430Xv2 (CPUXv2) 20-bit pipelined-fetch MCU GCC cost model [GCC16] *(unverified)*"
   (:addr-bits 20 :load-use-latency 2)
   ((:load 2 2 "LSU") (:store 3 3 "LSU") (:atomic 3 3 "LSU") (:branch 2 2 "BR")
    (:bitdeposit 20 20 10 :libgcc)))
  (msp430-mpy16-gcc nil "msp430-mpy16" "msp430" (:msp430 :hwmult-16)
   "TI MSP430 with 16-bit memory-mapped hardware multiplier (-mhwmult=16bit) GCC cost model [GCC16] *(unverified)*"
   (:has-hw-mul :mpy16)
   ((:mul 10 10 5 "LSU") (:mulh 14 14 7 "LSU"))
   :soft-float (88 92 295 930 315 980 78 30))
  (msp430-mpy32-gcc nil "msp430-mpy32" "msp430x" (:msp430 :msp430x :hwmult-32)
   "TI MSP430X with 32-bit hardware multiplier (-mhwmult=32bit) GCC cost model [GCC16] *(unverified)*"
   (:addr-bits 20 :has-hw-mul :mpy32)
   ((:mul 8 8 4 "LSU") (:mulh 10 10 5 "LSU"))
   :soft-float (84 78 285 900 305 950 75 30))
  (msp430-f5series-gcc nil "msp430-f5series" "430xv2" (:msp430 :msp430x :430xv2 :hwmult-f5series :20bit-addr)
   "TI MSP430 F5xx/F6xx (CPUXv2 + MPY32 at 0x04C0, -mhwmult=f5series) GCC cost model [GCC16] *(unverified)*"
   (:addr-bits 20 :load-use-latency 2 :has-hw-mul :f5series)
   ((:load 2 2 "LSU") (:store 3 3 "LSU") (:atomic 3 3 "LSU")
    (:mul 7 7 4 "LSU") (:mulh 9 9 5 "LSU"))
   :soft-float (80 72 275 870 295 920 72 28)))

(def-isa-cost-accessors msp430 :isas msp430 :default-model msp430-gcc)
