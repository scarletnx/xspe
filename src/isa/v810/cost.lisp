;;;; cost.lisp - NEC V810/V850/RH850 GCC-derived CPU cost models and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; NEC/Renesas V810, V850, V850E, V850E1, V850E2, V850E2V3 and V850E3V5 (RH850)
;;;; 32-bit RISC cost models from GCC gcc/config/v850/v850.cc and v850.md
;;;; [GCC16] *(unverified)*.

(in-package :isa.v810)

(defmacro def-v810-gcc-models ((&key base-props base-rows fpu-rows (src :gcc-md)) &body specs)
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
             collect `(defarchcost ,name :isa :v810 :default ,defaultp :src ,src
                        :doc ,doc
                        :props ,props
                        ,@(when sf `(:soft-float ,sf))
                        :rows ,rows))))

(def-v810-gcc-models
    (:base-props (:source "gcc/config/v850/v850.cc, v850.md"
                  :issue-width 1 :in-order t :pipeline-stages 5
                  :ports ("ALU" "MUL" "DIV" "LSU" "BR" "FPU"))
     :base-rows
     (((:alu :shift :setcc :carry :bitmanip :mov-f2i :mov-i2f) 1 1 "ALU") ((:select :bitcnt) 2 1 "ALU")
      (:bitdeposit 2 2 2 "ALU" :gcc-est) (:pause 1 1 "ALU" :gcc-est)
      (:timestamp 4 2 "ALU" :gcc-est) (:crc 8 6 4 "ALU" :gcc-est)
      (:mul 4 2 "MUL") (:mulh 5 2 "MUL") (:div32 36 36 "DIV") (:div64 76 72 48 "DIV" :gcc-rtx)
      (:branch 3 1 "BR") (:load 3 1 "LSU") (:store 1 1 "LSU")
      (:atomic 12 12 "LSU" :gcc-est) (:fence 6 6 "LSU" :gcc-est))
     :fpu-rows
     ((:libm 42 34 26 :gcc-est)
      ((:fadd :fmul :fround :fcvt :cvt-i2f :cvt-f2i) 5 2 "FPU") (:fma 9 3 2 "FPU" :gcc-est)
      (:fminmax 4 2 "FPU" :gcc-est) (:fcmp 3 1 "FPU") (:frcp 12 10 "FPU" :gcc-est)
      (:fdiv32 18 16 "FPU") (:fdiv64 36 32 16 "FPU" :gcc-rtx)
      (:fsqrt32 20 18 "FPU") (:fsqrt64 40 36 18 "FPU" :gcc-rtx)))
  ;; Primary default V850 GCC model (unchanged costs)
  (v850-gcc t "v850" "v850" (:v850 :mulh)
   "NEC V810/V850 5-stage pipelined 32-bit RISC cost model derived from GCC v850.cc/v850.md ([GCC16] *(unverified)*)"
   t () ())
  ;; Original NEC V810 (5-stage with hardware SP FPU, slower mul/div)
  (v810-gcc nil "v810" "v810" (:v810 :fpu-sp :bitstring)
   "NEC V810 (uPD70732) 5-stage 32-bit RISC + SP FPU GCC cost model [GCC16] *(unverified)*"
   t ()
   (((:mul :mulh) 13 13 "MUL") (:div32 38 38 "DIV")
    (:fadd 9 9 "FPU") (:fmul 8 8 "FPU") (:fdiv32 44 44 "FPU")
    (:fdiv64 190 190 90 :libgcc) (:fsqrt32 85 85 45 :libgcc) (:fsqrt64 210 210 100 :libgcc)))
  ;; V850E / V850E1 / V850E2 (integer cores without FPU)
  (v850e-gcc nil "v850e" "v850e" (:v850 :v850e :cmov :sxt :mul32 :div32 :no-fpu)
   "NEC V850E (-mv850e, CMOV/SXB/SXH/MUL/DIV, no FPU) GCC cost model [GCC16] *(unverified)*"
   nil (:ports ("ALU" "MUL" "DIV" "LSU" "BR")) ((:select 1 1 "ALU"))
   :soft-float (42 46 100 220 110 240 34 18))
  (v850e1-gcc nil "v850e1" "v850e1" (:v850 :v850e :v850e1 :cmov :sxt :mul32 :div32 :no-fpu)
   "NEC V850E1 (-mv850e1, faster MUL/load, no FPU) GCC cost model [GCC16] *(unverified)*"
   nil (:ports ("ALU" "MUL" "DIV" "LSU" "BR"))
   ((:select 1 1 "ALU") (:mul 3 1 "MUL") (:mulh 4 2 "MUL") (:div32 35 35 "DIV") (:load 2 1 "LSU"))
   :soft-float (40 44 96 210 105 230 32 16))
  (v850e2-gcc nil "v850e2" "v850e2" (:v850 :v850e :v850e1 :v850e2 :mac :sat :sch :no-fpu)
   "Renesas V850E2 (-mv850e2, 7-stage MAC/SAT/SCH, no FPU) GCC cost model [GCC16] *(unverified)*"
   nil (:pipeline-stages 7 :ports ("ALU" "MUL" "DIV" "LSU" "BR"))
   (((:select :bitcnt) 1 1 "ALU") (:mul 3 1 "MUL") (:div32 34 34 "DIV")
    (:load 2 1 "LSU") (:branch 2 1 "BR"))
   :soft-float (36 40 90 195 98 215 28 15))
  ;; V850E2V3 and V850E3V5 (RH850) with hardware IEEE 754 SP/DP FPU
  (v850e2v3-gcc nil "v850e2v3" "v850e2v3" (:v850 :v850e :v850e2 :v850e2v3 :mac :sat :sch :fpu-sp :fpu-dp)
   "Renesas V850E2V3 (-mv850e2v3, 7-stage + hardware SP/DP FPU) GCC cost model [GCC16] *(unverified)*"
   t (:pipeline-stages 7)
   (((:select :bitcnt) 1 1 "ALU") (:mul 3 1 "MUL") (:load 2 1 "LSU") (:branch 2 1 "BR")
    ((:fadd :fmul :fround :fcvt :cvt-i2f :cvt-f2i) 4 1 "FPU") (:fma 5 1 "FPU")
    ((:fdiv32 :fsqrt32) 16 14 "FPU") ((:fdiv64 :fsqrt64) 29 27 "FPU")))
  (v850e3v5-gcc nil "v850e3v5" "v850e3v5" (:v850 :v850e2v3 :v850e3v5 :rh850 :mac :sat :sch :ll-sc :fpu-sp :fpu-dp :fma)
   "Renesas RH850 (-mv850e3v5, 7-stage superscalar + FMA/SP/DP FPU + LL/SC) GCC cost model [GCC16] *(unverified)*"
   t (:issue-width 2 :pipeline-stages 7)
   ((:alu 1 0.5 "ALU") ((:select :bitcnt) 1 1 "ALU") (:mul 2 1 "MUL") (:mulh 3 1 "MUL")
    (:div32 18 18 "DIV") (:load 2 1 "LSU") (:branch 2 1 "BR") (:atomic 6 4 2 "LSU")
    ((:fadd :fmul :fround :fcvt :cvt-i2f :cvt-f2i) 3 1 "FPU") (:fma 4 1 "FPU")
    ((:fdiv32 :fsqrt32) 14 12 "FPU") ((:fdiv64 :fsqrt64) 26 24 "FPU"))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (def-isa-cost-accessors v810 :isas v810 :default-model v850-gcc))
