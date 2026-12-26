;;;; cost.lisp - Fujitsu FR-V VLIW GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Fujitsu FR-V VLIW (FR400/FR550) multi-issue cost model from GCC
;;;; gcc/config/frv/frv.cc and frv.md [GCC16] *(unverified)*.

(in-package :isa.frv)

(defarchcost frv-gcc :isa :frv
  :doc "Fujitsu FR-V VLIW FR400/FR550 multi-issue cost model from GCC frv.cc and frv.md [GCC16] *(unverified)*"
  :props (:source "GCC gcc/config/frv/frv.cc, frv.md [GCC16]"
          :dispatch 4 :gpr-regs 64 :vector-regs 64 :load-use-latency 3
          :mispredict 4 :taken-branch-penalty 1
          :ports ("I0" "I1" "F0" "F1" "M0" "M1" "B0" "B1"))
  :rows
  (((:alu :shift :select :setcc :carry :bitmanip) 1 0.5 "I0 I1")
   (:bitdeposit 2 1 2 "I0 I1") ((:bitcnt :store) 1 1 "I0")
   ((:mul :mulh :load :timestamp) 3 1 "I0")
   (:div32 19 19 "I0") (:div64 48 48 18 :gcc-soft) (:atomic 6 4 "I0") (:fence 4 4 "I0")
   (:branch 1 0.5 "B0 B1") (:pause 4 4)
   (:crc 8 4 6 "I0 I1" :gcc-soft) (:libm 36 28 18 :gcc-soft)
   ((:fadd :fmul) 3 0.5 "F0 F1") (:fma 4 0.5 "F0 F1") ((:fminmax :fcmp) 2 0.5 "F0 F1")
   ((:fround :fcvt :cvt-i2f :cvt-f2i) 3 1 "F0 F1") (:frcp 4 1 "F0")
   ((:fdiv32 :fsqrt32) 15 15 "F0") ((:fdiv64 :fsqrt64) 28 28 "F0")
   ((:mov-f2i :mov-i2f) 2 1 "I0 F0")
   ;; FR-V media SIMD pipes (M0/M1)
   ((:valu :vcmp :vshift :vshuf :vcvt) 1 0.5 "M0 M1")
   ((:vperm :vhadd :vsad) 2 0.5 "M0 M1") (:vmul 3 0.5 "M0 M1") (:vmul32 3 1 "M0 M1")
   (:vload 3 1 "I0") (:vstore 1 1 "I0")))

(def-isa-cost-accessors frv :isas frv :default-model frv-gcc)
