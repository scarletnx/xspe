;;;; cost.lisp - Adapteva Epiphany GCC-derived CPU cost models and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Adapteva Epiphany (Epiphany-III 16-core / Epiphany-IV 64-core) dual-issue
;;;; FP+IALU cost models from GCC gcc/config/epiphany/epiphany.cc and
;;;; epiphany.md [GCC16] *(unverified)*.
;;;; EPIPHANY-INSN-COST keeps GENERIC-CPU default so tests/golden/epiphany_cost.out
;;;; stays stable; (ARCH-COST-MODEL :epiphany) returns EPIPHANY-GCC.

(in-package :isa.epiphany)

(defmacro def-epiphany-gcc-models ((&key base-props base-rows soft-div) &body specs)
  `(progn
     ,@(loop for (name defaultp gcc-cpu arch features doc delta-props delta-rows) in specs
             for props = (let ((out (copy-list base-props)))
                           (loop for (k v) on (list* :priority :gcc :gcc-cpu gcc-cpu :arch arch
                                                     :isa-features features delta-props)
                                 by #'cddr
                                 do (setf (getf out k) v))
                           out)
             collect `(defarchcost ,name :isa :epiphany :default ,defaultp
                        :doc ,doc
                        :props ,props
                        :soft-div ,soft-div
                        :rows ,(append base-rows delta-rows)))))

(def-epiphany-gcc-models
    (:base-props (:source "GCC gcc/config/epiphany/epiphany.cc, epiphany.md [GCC16]"
                  :dispatch 2 :gpr-regs 64 :load-use-latency 2 :mispredict 3 :taken-branch-penalty 3
                  :ports ("IALU" "FPU" "MEM" "BR"))
     :soft-div (38 80)
     :base-rows
     (((:alu :shift :select :setcc :carry :bitmanip :mov-f2i :mov-i2f) 1 1 "IALU")
      (:bitcnt 4 4 4 "IALU") (:bitdeposit 3 3 3 "IALU") (:timestamp 2 1 "IALU")
      (:crc 10 8 8 "IALU" :gcc-soft)
      (:branch 1 1 "BR") (:load 2 1 "MEM") (:store 1 1 "MEM") (:atomic 8 8 2 "MEM")
      (:fence 4 4 "MEM") (:pause 4 4) (:libm 48 40 24 :gcc-soft)
      ((:mul :mulh :fadd :fmul :fma :fround :fcmp :cvt-i2f :cvt-f2i) 4 1 "FPU")
      (:fminmax 4 2 2 "FPU") (:frcp 16 16 10 "FPU" :gcc-soft) (:fcvt 20 20 14 :gcc-soft)
      (:fdiv32 24 24 16 "FPU" :gcc-soft) (:fdiv64 90 90 60 :gcc-soft)
      (:fsqrt32 28 28 18 "FPU" :gcc-soft) (:fsqrt64 100 100 64 :gcc-soft)))
  ;; Primary default Epiphany GCC model (unchanged costs)
  (epiphany-gcc t "epiphany32" "epiphany" (:epiphany :dual-issue :fpu-sp :mesh)
   "Adapteva Epiphany dual-issue FP+IALU cost model from GCC epiphany.cc and epiphany.md [GCC16] *(unverified)*"
   () ())
  (epiphany16-gcc nil "epiphany16" "epiphany16" (:epiphany :epiphany16 :dual-issue :fpu-sp :16-core :short-calls)
   "Adapteva Epiphany-III (E16G301, 16-core mesh, 16-bit compact/short-call) GCC cost model [GCC16] *(unverified)*"
   (:cores 16 :mesh-hop-latency 1) ((:atomic 6 6 2 "MEM")))
  (epiphany32-gcc nil "epiphany32" "epiphany32" (:epiphany :epiphany32 :dual-issue :fpu-sp :64-core)
   "Adapteva Epiphany-IV (E64G401, 64-core 32-bit mesh) GCC cost model [GCC16] *(unverified)*"
   (:cores 64 :mesh-hop-latency 2) ()))

(def-isa-cost-accessors epiphany :models-fn ep-models :model-isa-fn ep-model-isa
  :default-model generic-cpu)
