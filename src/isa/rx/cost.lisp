;;;; cost.lisp - Renesas RX GCC-derived CPU cost models and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Renesas RX (RX100/RX200/RX600/RX610/RXv2/RXv3/RXv3-DFPU) cost models from
;;;; GCC gcc/config/rx/rx.cc, rx.md and rx.opt [GCC16] *(unverified)*.

(in-package :isa.rx)

(defmacro def-rx-gcc-models ((&key base-props base-rows fpu-rows) &body specs)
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
             collect `(defarchcost ,name :isa :rx :default ,defaultp
                        :doc ,doc
                        :props ,props
                        ,@(when sf `(:soft-float ,sf))
                        :rows ,rows))))

(def-rx-gcc-models
    (:base-props (:gcc-backend "rx" :word-bits 32 :gpr-regs 16 :vector-regs 0
                  :dispatch 1 :issue-width 1 :pipeline :in-order-5stage
                  :load-use-latency 2 :taken-branch-penalty 2 :mispredict 2
                  :has-hw-mul t :has-hw-div t :has-fpu :single :soft-float nil
                  :ports ("ALU" "MUL" "DIV" "FPU" "LSU" "BR"))
     :base-rows
     (((:alu :shift :select :setcc :carry :bitmanip :fence :mov-f2i :mov-i2f) 1 1 "ALU")
      (:pause 2 2 "ALU") (:bitdeposit 3 3 3 "ALU") (:mul 1 1 "MUL") (:mulh 2 2 "MUL")
      (:div32 18 18 "DIV") (:div64 140 140 45 :libgcc) (:branch 3 1 "BR")
      ((:load :timestamp) 2 1 "LSU") (:store 1 1 "LSU") (:atomic 3 3 "LSU")
      (:bitcnt 12 12 8 :libgcc) (:crc 14 14 10 :libgcc))
     :fpu-rows
     ((:libm 90 90 35 :libgcc)
      ((:fadd :fmul) 4 1 "FPU") (:fma 8 2 2 "FPU") ((:fdiv32 :fsqrt32 :frcp) 16 16 "FPU")
      ((:fround :cvt-i2f :cvt-f2i) 2 1 "FPU") (:fminmax 4 2 2 "FPU") (:fcmp 1 1 "FPU")
      (:fdiv64 220 220 95 :libgcc) (:fsqrt64 240 240 105 :libgcc) (:fcvt 30 30 18 :libgcc)))
  ;; Primary default RX GCC model (unchanged costs)
  (rx-gcc t "rx600" "rxv1" (:rxv1 :dsp :fpu-sp)
   "Renesas RX 32-bit 5-stage pipeline with hardware SP FPU GCC cost model [GCC16] *(unverified)*"
   t () ())
  ;; RX100 / RX200 (no hardware FPU)
  (rx100-gcc nil "rx100" "rxv1" (:rxv1 :no-fpu)
   "Renesas RX100 3-stage low-power core (no FPU) GCC cost model [GCC16] *(unverified)*"
   nil (:pipeline :in-order-3stage :has-fpu nil :soft-float t :ports ("ALU" "MUL" "DIV" "LSU" "BR"))
   ((:mul 2 1 "MUL") (:div32 20 20 "DIV"))
   :soft-float (42 38 110 310 120 340 36 18))
  (rx200-gcc nil "rx200" "rxv1" (:rxv1 :dsp :no-fpu)
   "Renesas RX200 5-stage MCU core (no FPU) GCC cost model [GCC16] *(unverified)*"
   nil (:has-fpu nil :soft-float t :ports ("ALU" "MUL" "DIV" "LSU" "BR")) ()
   :soft-float (38 34 100 280 110 310 32 16))
  ;; RX600 / RX610 (RXv1 + SP FPU)
  (rx600-gcc nil "rx600" "rxv1" (:rxv1 :dsp :fpu-sp)
   "Renesas RX600 5-stage core with SP FPU GCC cost model [GCC16] *(unverified)*"
   t () ())
  (rx610-gcc nil "rx610" "rxv1" (:rxv1 :dsp :fpu-sp)
   "Renesas RX610 early RXv1 5-stage core with SP FPU GCC cost model [GCC16] *(unverified)*"
   t () ((:div32 20 20 "DIV")))
  ;; RXv2 / RXv3 (enhanced SP FPU, dual accumulators)
  (rxv2-gcc nil "rxv2" "rxv2" (:rxv1 :rxv2 :dsp :dsp2 :fpu-sp)
   "Renesas RXv2 enhanced 5-stage core (dual ACC, fast SP FPU) GCC cost model [GCC16] *(unverified)*"
   t (:taken-branch-penalty 1 :mispredict 2)
   ((:branch 2 1 "BR") ((:fadd :fmul) 3 1 "FPU") ((:fdiv32 :fsqrt32 :frcp) 14 14 "FPU")))
  (rxv3-gcc nil "rxv3" "rxv3" (:rxv1 :rxv2 :rxv3 :dsp :dsp2 :fpu-sp :save-bank)
   "Renesas RXv3 5-stage core (register bank save, fast SP FPU) GCC cost model [GCC16] *(unverified)*"
   t (:taken-branch-penalty 1 :mispredict 2)
   ((:branch 2 1 "BR") (:div32 16 16 "DIV")
    ((:fadd :fmul) 3 1 "FPU") ((:fdiv32 :fsqrt32 :frcp) 12 12 "FPU")))
  ;; RXv3-DFPU (hardware IEEE 754 double-precision FPU DR0..DR15)
  (rxv3-dfpu-gcc nil "rxv3-dfpu" "rxv3" (:rxv1 :rxv2 :rxv3 :dsp :dsp2 :fpu-sp :fpu-dp :dfpu :save-bank)
   "Renesas RXv3-DFPU 5-stage core with hardware SP+DP FPU GCC cost model [GCC16] *(unverified)*"
   t (:has-fpu :double :taken-branch-penalty 1 :mispredict 2)
   ((:branch 2 1 "BR") (:div32 16 16 "DIV")
    ((:fadd :fmul) 3 1 "FPU") (:fma 6 2 2 "FPU") ((:fdiv32 :fsqrt32 :frcp) 12 12 "FPU")
    (:fdiv64 24 24 "FPU") (:fsqrt64 26 26 "FPU") (:fcvt 2 1 "FPU"))))

(def-isa-cost-accessors rx :models-fn rx-models :model-isa-fn rx-model-isa :default-model rx-gcc)
