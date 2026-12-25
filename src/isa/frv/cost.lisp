;;;; cost.lisp - Fujitsu FR-V VLIW GCC-derived CPU cost models and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Fujitsu FR-V VLIW (FR300/FR400/FR405/FR450/FR500/FR550/Tomcat) multi-issue
;;;; cost models from GCC gcc/config/frv/frv.cc and frv.md [GCC16] *(unverified)*.

(in-package :isa.frv)

(defmacro def-frv-gcc-models ((&key base-props base-rows fpu-rows media-rows) &body specs)
  `(progn
     ,@(loop for (name defaultp gcc-cpu arch features doc fpu-p media-p delta-props delta-rows . extra) in specs
             for props = (let ((out (copy-list base-props)))
                           (loop for (k v) on (list* :priority :gcc :gcc-cpu gcc-cpu :arch arch
                                                     :isa-features features delta-props)
                                 by #'cddr
                                 do (setf (getf out k) v))
                           out)
             for sf = (getf extra :soft-float)
             for rows = (append base-rows (when fpu-p fpu-rows) (when media-p media-rows) delta-rows)
             collect `(defarchcost ,name :isa :frv :default ,defaultp
                        :doc ,doc
                        :props ,props
                        ,@(when sf `(:soft-float ,sf))
                        :rows ,rows))))

(def-frv-gcc-models
    (:base-props (:source "GCC gcc/config/frv/frv.cc, frv.md [GCC16]"
                  :dispatch 4 :gpr-regs 64 :vector-regs 64 :load-use-latency 3
                  :mispredict 4 :taken-branch-penalty 1
                  :ports ("I0" "I1" "F0" "F1" "M0" "M1" "B0" "B1"))
     :base-rows
     (((:alu :shift :select :setcc :carry :bitmanip) 1 0.5 "I0 I1")
      (:bitdeposit 2 1 2 "I0 I1") ((:bitcnt :store) 1 1 "I0")
      ((:mul :mulh :load :timestamp) 3 1 "I0")
      (:div32 19 19 "I0") (:div64 48 48 18 :gcc-soft) (:atomic 6 4 "I0") (:fence 4 4 "I0")
      (:branch 1 0.5 "B0 B1") (:pause 4 4)
      (:crc 8 4 6 "I0 I1" :gcc-soft))
     :fpu-rows
     ((:libm 36 28 18 :gcc-soft)
      ((:fadd :fmul) 3 0.5 "F0 F1") (:fma 4 0.5 "F0 F1") ((:fminmax :fcmp) 2 0.5 "F0 F1")
      ((:fround :fcvt :cvt-i2f :cvt-f2i) 3 1 "F0 F1") (:frcp 4 1 "F0")
      ((:fdiv32 :fsqrt32) 15 15 "F0") ((:fdiv64 :fsqrt64) 28 28 "F0")
      ((:mov-f2i :mov-i2f) 2 1 "I0 F0"))
     :media-rows
     (((:valu :vcmp :vshift :vshuf :vcvt) 1 0.5 "M0 M1")
      ((:vperm :vhadd :vsad) 2 0.5 "M0 M1") (:vmul 3 0.5 "M0 M1") (:vmul32 3 1 "M0 M1")
      (:vload 3 1 "I0") (:vstore 1 1 "I0")))
  ;; Primary default FR-V GCC model (unchanged costs)
  (frv-gcc t "fr550" "frv" (:vliw :fpu-sp :fpu-dp :media :fr550)
   "Fujitsu FR-V VLIW FR400/FR550 multi-issue cost model from GCC frv.cc and frv.md [GCC16] *(unverified)*"
   t t () ())
  ;; Integer / media-only FR300/FR400/FR405/FR450 (no hardware FPU)
  (fr300-gcc nil "fr300" "fr300" (:vliw2 :int :no-fpu :no-media)
   "Fujitsu FR-V FR300 2-wide integer VLIW core (no FPU/media) GCC cost model [GCC16] *(unverified)*"
   nil nil (:dispatch 2 :gpr-regs 32 :vector-regs 0 :ports ("I0" "I1" "B0"))
   ((:branch 1 1 "B0"))
   :soft-float (34 38 78 160 86 175 26 14))
  (fr400-gcc nil "fr400" "fr400" (:vliw2 :int :imac :media2 :no-fpu)
   "Fujitsu FR-V FR400 2-wide VLIW core (integer MAC + 2 media pipes, no FPU) GCC cost model [GCC16] *(unverified)*"
   nil t (:dispatch 2 :gpr-regs 32 :vector-regs 32 :ports ("I0" "I1" "M0" "M1" "B0"))
   (((:mul :mulh) 2 1 "I0") (:branch 1 1 "B0"))
   :soft-float (30 34 72 150 80 165 24 12))
  (fr405-gcc nil "fr405" "fr405" (:vliw2 :int :imac :media2 :acc8 :no-fpu)
   "Fujitsu FR-V FR405 2-wide VLIW core (8 media acc + integer MAC, no FPU) GCC cost model [GCC16] *(unverified)*"
   nil t (:dispatch 2 :gpr-regs 32 :vector-regs 32 :ports ("I0" "I1" "M0" "M1" "B0"))
   (((:mul :mulh) 2 1 "I0") (:vmul 2 0.5 "M0 M1") (:branch 1 1 "B0"))
   :soft-float (30 34 72 150 80 165 24 12))
  (fr450-gcc nil "fr450" "fr450" (:vliw4 :int :imac :media2 :acc8 :no-fpu)
   "Fujitsu FR-V FR450 4-wide VLIW core (64 GPR/media, 8 acc, no FPU) GCC cost model [GCC16] *(unverified)*"
   nil t (:dispatch 4 :gpr-regs 64 :vector-regs 64 :ports ("I0" "I1" "M0" "M1" "B0" "B1"))
   (((:mul :mulh) 2 1 "I0") (:vmul 2 0.5 "M0 M1"))
   :soft-float (28 32 68 144 76 160 22 12))
  ;; FPU + media VLIW cores (FR500, FR550, Tomcat)
  (fr500-gcc nil "fr500" "fr500" (:vliw4 :int :fpu-sp :media2)
   "Fujitsu FR-V FR500 4-wide VLIW core (2 SP FPU + 2 media pipes) GCC cost model [GCC16] *(unverified)*"
   t t (:dispatch 4)
   ((:fdiv64 90 90 45 :libgcc) (:fsqrt64 100 100 50 :libgcc)))
  (fr550-gcc nil "fr550" "fr550" (:vliw8 :int :fpu-sp :fpu-dp :media4)
   "Fujitsu FR-V FR550 8-wide VLIW core (SP/DP FPU + 4 media pipes) GCC cost model [GCC16] *(unverified)*"
   t t (:dispatch 4)
   ((:vmul 2 0.5 "M0 M1") ((:fdiv32 :fsqrt32) 14 14 "F0") ((:fdiv64 :fsqrt64) 26 26 "F0")))
  (tomcat-gcc nil "tomcat" "tomcat" (:vliw4 :int :imac :fpu-sp :media2)
   "Fujitsu FR-V Tomcat 4-wide VLIW core GCC cost model [GCC16] *(unverified)*"
   t t (:dispatch 4)
   ((:fdiv64 90 90 45 :libgcc) (:fsqrt64 100 100 50 :libgcc))))

(def-isa-cost-accessors frv :isas frv :default-model frv-gcc)
