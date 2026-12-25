;;;; cost.lisp - Andes NDS32 (AndeStar V3) GCC-derived CPU cost models and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; AndesCore N6/N7/N8/N9/N10/N12/N13/E8/D10/D15 32-bit RISC cost models from
;;;; GCC gcc/config/nds32/nds32-cost.cc and nds32-*.md [GCC16] *(unverified)*.

(in-package :isa.nds32)

(defmacro def-nds32-gcc-models ((&key base-props base-rows fpu-rows (src :gcc-md)) &body specs)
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
             collect `(defarchcost ,name :isa :nds32 :default ,defaultp :src ,src
                        :doc ,doc
                        :props ,props
                        ,@(when sf `(:soft-float ,sf))
                        :rows ,rows))))

(def-nds32-gcc-models
    (:base-props (:source "gcc/config/nds32/nds32-cost.cc, nds32-n13.md"
                  :issue-width 1 :in-order t :pipeline-stages 8
                  :ports ("ALU" "MUL" "DIV" "LSU" "BR" "FPU"))
     :base-rows
     (((:alu :shift :select :setcc :carry :bitcnt :bitmanip) 1 1 "ALU")
      (:bitdeposit 2 1 "ALU" :gcc-est) (:pause 4 4 "ALU" :gcc-est)
      (:timestamp 4 2 "ALU" :gcc-est) (:crc 6 4 3 "ALU" :gcc-est)
      (:mul 3 1 "MUL") (:mulh 4 2 "MUL") (:div32 34 34 "DIV") (:div64 72 68 32 "DIV" :gcc-rtx)
      (:branch 2 1 "BR") (:load 2 1 "LSU") (:store 1 1 "LSU")
      (:atomic 6 4 2 "LSU" :gcc-est) (:fence 6 6 "LSU" :gcc-est))
     :fpu-rows
     ((:libm 36 28 24 :gcc-est)
      ((:fadd :fmul :fma :fround :fcvt :cvt-i2f :cvt-f2i) 4 1 "FPU") (:frcp 4 1 "FPU" :gcc-est)
      ((:fdiv32 :fsqrt32) 15 14 "FPU") ((:fdiv64 :fsqrt64) 28 26 "FPU")
      (:fminmax 3 1 "FPU") ((:fcmp :mov-f2i :mov-i2f) 2 1 "FPU")))
  ;; Primary default NDS32 GCC model (N13, unchanged costs)
  (nds32-n13-gcc t "n13" "v3" (:v3 :16bit :perf :perf2 :mac :div :fpu-sp :fpu-dp)
   "AndesCore N13 (NDS32 v3) cost model derived from GCC nds32-cost.cc/nds32-n13.md ([GCC16] *(unverified)*)"
   t () ())
  ;; V3M MCU cores (no FPU: N6, N7, N8, E8)
  (nds32-n6-gcc nil "n6" "v3m" (:v3m :16bit :no-fpu)
   "AndesCore N6 (NDS32 v3m 2-stage MCU, no FPU) GCC cost model [GCC16] *(unverified)*"
   nil (:pipeline-stages 2 :ports ("ALU" "MUL" "DIV" "LSU" "BR"))
   ((:mul 4 2 "MUL") (:mulh 5 3 "MUL") ((:mov-f2i :mov-i2f) 2 2 "ALU"))
   :soft-float (40 44 96 220 105 240 32 16))
  (nds32-n7-gcc nil "n7" "v3m" (:v3m :16bit :no-fpu)
   "AndesCore N7 (NDS32 v3m 3-stage MCU, no FPU) GCC cost model [GCC16] *(unverified)*"
   nil (:pipeline-stages 3 :ports ("ALU" "MUL" "DIV" "LSU" "BR"))
   (((:mov-f2i :mov-i2f) 2 2 "ALU"))
   :soft-float (36 40 90 200 98 220 28 15))
  (nds32-n8-gcc nil "n8" "v3m" (:v3m :16bit :perf :no-fpu)
   "AndesCore N8 (NDS32 v3m 3-stage MCU, no FPU) GCC cost model [GCC16] *(unverified)*"
   nil (:pipeline-stages 3 :ports ("ALU" "MUL" "DIV" "LSU" "BR"))
   (((:mov-f2i :mov-i2f) 2 2 "ALU"))
   :soft-float (34 38 85 190 92 210 26 14))
  (nds32-e8-gcc nil "e8" "v3m" (:v3m :16bit :perf :low-power :no-fpu)
   "AndesCore E8 (NDS32 v3m 3-stage compact core, no FPU) GCC cost model [GCC16] *(unverified)*"
   nil (:pipeline-stages 3 :ports ("ALU" "MUL" "DIV" "LSU" "BR"))
   (((:mov-f2i :mov-i2f) 2 2 "ALU"))
   :soft-float (34 38 85 190 92 210 26 14))
  ;; 5-stage V3 cores (N9 integer, N10 SP-FPU, D10 DSP+SP-FPU)
  (nds32-n9-gcc nil "n9" "v3" (:v3 :16bit :perf :mac :div :no-fpu)
   "AndesCore N9 (NDS32 v3 5-stage core, no FPU) GCC cost model [GCC16] *(unverified)*"
   nil (:pipeline-stages 5 :ports ("ALU" "MUL" "DIV" "LSU" "BR"))
   (((:mov-f2i :mov-i2f) 2 2 "ALU"))
   :soft-float (30 34 78 175 84 195 24 12))
  (nds32-n10-gcc nil "n10" "v3" (:v3 :16bit :perf :perf2 :mac :div :fpu-sp)
   "AndesCore N10 (NDS32 v3 5-stage core with SP FPU) GCC cost model [GCC16] *(unverified)*"
   t (:pipeline-stages 5)
   ((:fdiv64 160 160 64 :libgcc) (:fsqrt64 180 180 72 :libgcc)))
  (nds32-d10-gcc nil "d10" "v3" (:v3 :16bit :perf :perf2 :dsp :mac :div :fpu-sp)
   "AndesCore D10 (NDS32 v3 5-stage DSP + SP FPU core) GCC cost model [GCC16] *(unverified)*"
   t (:pipeline-stages 5 :has-dsp-simd t)
   ((:mul 2 1 "MUL") (:mulh 3 1 "MUL") (:fdiv64 160 160 64 :libgcc) (:fsqrt64 180 180 72 :libgcc)))
  ;; 8-stage V3 cores (N12, dual-issue D15)
  (nds32-n12-gcc nil "n12" "v3" (:v3 :16bit :perf :perf2 :mac :div :fpu-sp :fpu-dp)
   "AndesCore N12 (NDS32 v3 8-stage core with SP/DP FPU) GCC cost model [GCC16] *(unverified)*"
   t (:pipeline-stages 8) ((:load 3 1 "LSU") (:branch 3 1 "BR")))
  (nds32-d15-gcc nil "d15" "v3" (:v3 :16bit :perf :perf2 :dsp :mac :div :fpu-sp :fpu-dp :dual-issue)
   "AndesCore D15 (NDS32 v3 8-stage dual-issue DSP + SP/DP FPU) GCC cost model [GCC16] *(unverified)*"
   t (:issue-width 2 :pipeline-stages 8 :has-dsp-simd t)
   ((:alu 1 0.5 "ALU") (:mul 2 1 "MUL") (:mulh 3 1 "MUL")
    ((:fdiv32 :fsqrt32) 14 12 "FPU") ((:fdiv64 :fsqrt64) 26 24 "FPU"))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (def-isa-cost-accessors nds32 :isas (nds32 nds16) :fn-prefix nds :default-model nds32-n13-gcc))
