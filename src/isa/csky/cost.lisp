;;;; cost.lisp - C-SKY GCC-derived CPU cost models and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; C-SKY CK801/CK802/CK803/CK807/CK810/CK860 ABIv2 32-bit RISC cost models
;;;; from GCC gcc/config/csky/csky.cc, csky_cores.def and csky_pipeline_*.md
;;;; [GCC16] *(unverified)*.

(in-package :isa.csky)

(defmacro def-csky-gcc-models ((&key base-props base-rows fpu-rows) &body specs)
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
             collect `(defarchcost ,name :isa :csky :default ,defaultp
                        :doc ,doc
                        :props ,props
                        ,@(when sf `(:soft-float ,sf))
                        :rows ,rows))))

(def-csky-gcc-models
    (:base-props (:source "GCC gcc/config/csky/csky.cc, csky.md [GCC16]"
                  :dispatch 2 :gpr-regs 32 :load-use-latency 2 :mispredict 5 :taken-branch-penalty 1
                  :ports ("ALU0" "ALU1" "MEM" "MUL" "FPU" "BR"))
     :base-rows
     ((:alu 1 0.5 "ALU0 ALU1")
      ((:shift :select :setcc :carry :bitcnt :bitmanip :bitdeposit) 1 1 "ALU0")
      ((:mul :mulh) 3 1 "MUL") (:div32 18 18 "MUL") (:div64 48 48 18 :gcc-soft)
      (:branch 1 1 "BR") (:load 2 1 "MEM") (:store 1 1 "MEM") (:atomic 6 4 2 "MEM")
      (:fence 4 4 "MEM") (:pause 4 4) (:timestamp 4 2 "ALU0")
      (:crc 8 6 6 "ALU0 ALU1" :gcc-soft))
     :fpu-rows
     ((:libm 40 32 20 :gcc-soft)
      ((:fadd :fmul :frcp :fround :fcvt :cvt-i2f :cvt-f2i) 4 1 "FPU") (:fma 5 1 "FPU")
      ((:fdiv32 :fsqrt32) 14 14 "FPU") ((:fdiv64 :fsqrt64) 26 26 "FPU")
      ((:fminmax :fcmp) 2 1 "FPU") ((:mov-f2i :mov-i2f) 2 1 "ALU0 FPU")))
  ;; Primary default C-SKY GCC model (unchanged costs)
  (csky-gcc t "ck810" "ck810" (:abiv2 :ck810 :cache :mmu :fpu-v2)
   "C-SKY CK810/CK860 32-bit RISC cost model from GCC csky.cc and csky.md [GCC16] *(unverified)*"
   t () ())
  ;; Single-issue embedded cores (CK801, CK802, CK803, CK807; no FPU)
  (ck801-gcc nil "ck801" "ck801" (:abiv2 :ck801 :16gpr :no-fpu)
   "C-SKY CK801 2-stage ultra-low-power 16-GPR MCU (no FPU) GCC cost model [GCC16] *(unverified)*"
   nil (:dispatch 1 :gpr-regs 16 :pipeline-stages 2 :mispredict 2 :ports ("ALU0" "MEM" "MUL" "BR"))
   ((:alu 1 1 "ALU0") ((:mul :mulh) 4 4 "MUL") (:div32 34 34 "MUL") ((:mov-f2i :mov-i2f) 2 2 "ALU0"))
   :soft-float (48 54 115 260 125 280 38 20))
  (ck802-gcc nil "ck802" "ck802" (:abiv2 :ck802 :nvic :no-fpu)
   "C-SKY CK802 3-stage 32-GPR MCU (no FPU) GCC cost model [GCC16] *(unverified)*"
   nil (:dispatch 1 :pipeline-stages 3 :mispredict 3 :ports ("ALU0" "MEM" "MUL" "BR"))
   ((:alu 1 1 "ALU0") ((:mul :mulh) 3 2 "MUL") (:div32 32 32 "MUL") ((:mov-f2i :mov-i2f) 2 2 "ALU0"))
   :soft-float (42 46 105 240 115 260 34 18))
  (ck803-gcc nil "ck803" "ck803" (:abiv2 :ck803 :dsp :no-fpu)
   "C-SKY CK803 3-stage DSP-capable MCU (no FPU) GCC cost model [GCC16] *(unverified)*"
   nil (:dispatch 1 :pipeline-stages 3 :mispredict 3 :ports ("ALU0" "MEM" "MUL" "BR"))
   ((:alu 1 1 "ALU0") ((:mul :mulh) 2 1 "MUL") (:div32 20 20 "MUL") ((:mov-f2i :mov-i2f) 2 2 "ALU0"))
   :soft-float (38 42 96 220 105 240 30 16))
  (ck807-gcc nil "ck807" "ck807" (:abiv2 :ck807 :cache :dsp :no-fpu)
   "C-SKY CK807 5-stage embedded core (no FPU) GCC cost model [GCC16] *(unverified)*"
   nil (:dispatch 1 :pipeline-stages 5 :mispredict 4 :ports ("ALU0" "MEM" "MUL" "BR"))
   ((:alu 1 1 "ALU0") (:div32 19 19 "MUL") ((:mov-f2i :mov-i2f) 2 2 "ALU0"))
   :soft-float (36 40 90 205 98 225 28 15))
  ;; Application cores with FPU (CK810 FPUv2, CK860 OoO + FPUv3/VDSP)
  (ck810-gcc nil "ck810" "ck810" (:abiv2 :ck810 :cache :mmu :fpu-v2)
   "C-SKY CK810 8-stage core with FPUv2 GCC cost model [GCC16] *(unverified)*"
   t (:pipeline-stages 8) ())
  (ck860-gcc nil "ck860" "ck860" (:abiv2 :ck860 :ooo :smp :fpu-v3 :vdsp)
   "C-SKY CK860 10-stage 2-wide OoO core with FPUv3/VDSP GCC cost model [GCC16] *(unverified)*"
   t (:in-order nil :pipeline-stages 10 :mispredict 10 :vector-regs 32)
   ((:shift 1 0.5 "ALU0 ALU1") (:div32 12 10 "MUL") (:load 3 0.5 "MEM")
    (:fadd 3 0.5 "FPU") ((:fmul :fma) 4 0.5 "FPU")
    ((:fdiv32 :fsqrt32) 10 8 "FPU") ((:fdiv64 :fsqrt64) 18 16 "FPU"))))

(def-isa-cost-accessors csky :models-fn csky-models :model-isa-fn csky-model-isa
  :default-model csky-gcc)
