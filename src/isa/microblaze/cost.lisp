;;;; cost.lisp - Xilinx MicroBlaze GCC-derived CPU cost models and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Xilinx/AMD MicroBlaze (area, perf, FPU, v10.0, v11.0) soft-core RISC cost
;;;; models from GCC gcc/config/microblaze/microblaze.cc and microblaze.md
;;;; [GCC16] *(unverified)*.

(in-package :isa.microblaze)

(defmacro def-microblaze-gcc-models ((&key base-props base-rows div-rows fpu-rows) &body specs)
  `(progn
     ,@(loop for (name defaultp gcc-cpu arch features doc div-p fpu-p delta-props delta-rows . extra) in specs
             for props = (let ((out (copy-list base-props)))
                           (loop for (k v) on (list* :priority :gcc :gcc-cpu gcc-cpu :arch arch
                                                     :isa-features features delta-props)
                                 by #'cddr
                                 do (setf (getf out k) v))
                           out)
             for sd = (getf extra :soft-div)
             for sf = (getf extra :soft-float)
             for rows = (append base-rows (when div-p div-rows) (when fpu-p fpu-rows) delta-rows)
             collect `(defarchcost ,name :isa :microblaze :default ,defaultp
                        :doc ,doc
                        :props ,props
                        ,@(when sd `(:soft-div ,sd))
                        ,@(when sf `(:soft-float ,sf))
                        :rows ,rows))))

(def-microblaze-gcc-models
    (:base-props (:source "GCC gcc/config/microblaze/microblaze.cc, microblaze.md [GCC16]"
                  :dispatch 1 :gpr-regs 32 :load-use-latency 2 :mispredict 3 :taken-branch-penalty 2
                  :ports ("ALU" "BS" "MEM" "MUL" "DIV" "FPU" "BR"))
     :base-rows
     (((:alu :select :setcc :carry :bitcnt :mov-f2i :mov-i2f) 1 1 "ALU")
      ((:shift :bitmanip :bitdeposit) 2 1 "BS") ((:mul :mulh) 3 1 "MUL")
      (:branch 1 1 "BR") (:load 2 1 "MEM") (:store 1 1 "MEM") (:atomic 4 4 2 "MEM")
      (:fence 3 3 "MEM") (:pause 4 4) (:timestamp 4 4 "ALU")
      (:crc 10 10 8 "ALU" :gcc-soft))
     :div-rows
     ((:div32 34 34 "DIV") (:div64 78 78 60 :gcc-soft))
     :fpu-rows
     ((:libm 56 52 32 :gcc-soft)
      ((:fadd :fmul :fround :cvt-i2f :cvt-f2i) 6 1 "FPU") (:fma 12 2 2 "FPU")
      ((:fdiv32 :frcp) 30 30 "FPU") (:fsqrt32 29 29 "FPU")
      (:fminmax 4 2 2 "FPU") (:fcmp 3 1 "FPU")
      (:fdiv64 110 110 70 :gcc-soft) (:fsqrt64 120 120 75 :gcc-soft) (:fcvt 20 20 14 :gcc-soft)))
  ;; Primary default MicroBlaze GCC model (unchanged costs)
  (microblaze-gcc t "v10.0" "microblaze" (:base :barrel :mul :div :pcmp :fpu-sp)
   "Xilinx/AMD MicroBlaze 5-stage soft-core RISC cost model from GCC microblaze.cc and microblaze.md [GCC16] *(unverified)*"
   t t () ())
  ;; Area-optimized 3-stage core (no BS, MUL, DIV, or FPU)
  (mb-area-gcc nil "mb-area" "microblaze" (:base :3stage :area-opt :no-barrel :no-mul :no-div :no-fpu)
   "Xilinx/AMD MicroBlaze 3-stage area-optimized soft-core (no BS/MUL/DIV/FPU) GCC cost model [GCC16] *(unverified)*"
   nil nil (:pipeline-stages 3 :mispredict 2 :ports ("ALU" "MEM" "BR"))
   (((:shift :bitmanip :bitdeposit) 8 8 8 "ALU") ((:mul :mulh) 36 36 28 :libgcc))
   :soft-div (68 150) :soft-float (48 56 120 260 130 280 38 22))
  ;; Performance-optimized 5-stage integer core (BS + MUL + DIV, no FPU)
  (mb-perf-gcc nil "mb-perf" "microblaze" (:base :5stage :perf-opt :barrel :mul :mul64 :div :pcmp :no-fpu)
   "Xilinx/AMD MicroBlaze 5-stage performance integer soft-core (BS/MUL/DIV, no FPU) GCC cost model [GCC16] *(unverified)*"
   t nil (:pipeline-stages 5 :ports ("ALU" "BS" "MEM" "MUL" "DIV" "BR")) ()
   :soft-float (38 42 96 200 105 220 30 18))
  ;; 5-stage core with extended SP FPU
  (mb-fpu-gcc nil "mb-fpu" "microblaze" (:base :5stage :barrel :mul :mul64 :div :pcmp :fpu-sp :fpu-sqrt)
   "Xilinx/AMD MicroBlaze 5-stage soft-core with extended SP FPU GCC cost model [GCC16] *(unverified)*"
   t t (:pipeline-stages 5) ())
  ;; GCC -mcpu=v10.0 and -mcpu=v11.0
  (mb-v10-gcc nil "v10.0" "v10.0" (:base :v10 :5stage :barrel :mul :mul64 :div :pcmp :rev :ll-sc :fpu-sp)
   "Xilinx/AMD MicroBlaze v10.0 (-mcpu=v10.0) GCC cost model [GCC16] *(unverified)*"
   t t (:pipeline-stages 5) ())
  (mb-v11-gcc nil "v11.0" "v11.0" (:base :v11 :5stage :barrel :mul :mul64 :div :pcmp :rev :ll-sc :bitfield :fpu-sp)
   "Xilinx/AMD MicroBlaze v11.0 (-mcpu=v11.0, bsefi/bsifi bitfield) GCC cost model [GCC16] *(unverified)*"
   t t (:pipeline-stages 5 :mispredict 2)
   (((:bitmanip :bitdeposit) 1 1 "BS") ((:fadd :fmul) 5 1 "FPU"))))

(def-isa-cost-accessors microblaze :isas microblaze :fn-prefix mb :default-model microblaze-gcc)
