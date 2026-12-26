;;;; cost.lisp - Intel Itanium (IA-64) instruction cost pricing and GCC-derived Itanium 2 EPIC cost model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Intel Itanium 2 (McKinley/Madison, 6-wide EPIC VLIW) cost model derived from
;;;; GCC gcc/config/ia64/ia64.cc and itanium2.md [GCC16] *(unverified)* and [ITANIUM].

(in-package :isa.ia64)

(defarchcost ia64-itanium2-gcc :isa :ia64
  :doc "Intel Itanium 2 (McKinley/Madison, 6-wide EPIC VLIW: 2 bundles/cycle, I0..I1 M0..M3 F0..F1 B0..B2) derived from GCC gcc/config/ia64/ia64.cc and itanium2.md [GCC16] *(unverified)*"
  :props (:source :gcc :gcc-backend "ia64" :gcc-tune "itanium2"
          :issue-width 6 :bundle-slots 3 :bundles-per-cycle 2 :epic t
          :in-order t :load-use-latency 1 :mispredict 6
          :l1i-line 64 :l1d-line 64 :gpr-regs 128 :vector-regs 128
          :features ("ia64" "itanium2" "brl" "fp82" "fpp"))
  :rows
  ((:alu 1 0.17 "I0 I1 M0 M1 M2 M3") ((:select :setcc :carry) 1 0.25 "I0 I1 M0 M1")
   ((:shift :bitmanip :bitdeposit) 1 0.5 "I0 I1") (:bitcnt 2 1.0 "I0")
   (:branch 1 0.33 "B0 B1 B2") (:load 1 0.5 "M0 M1") (:store 1 0.5 "M2 M3")
   (:atomic 12 8.0 "M0") (:fence 8 8.0 "M0") (:pause 4 4.0 "I0 M0") (:timestamp 6 4.0 "M0")
   (:crc 8 4.0 4 "I0 I1") (:libm 20 12.0 16 "F0 F1")
   ((:mul :mulh :fadd :fmul :fma :frcp :fround :fminmax :fcvt :cvt-i2f :cvt-f2i) 4 0.5 "F0 F1")
   (:fcmp 2 0.5 "F0 F1") (:div32 22 12.0 8 "F0 F1") (:div64 28 16.0 10 "F0 F1")
   (:fdiv32 18 10.0 6 "F0 F1") (:fdiv64 24 14.0 8 "F0 F1")
   (:fsqrt32 20 12.0 7 "F0 F1") (:fsqrt64 26 16.0 9 "F0 F1")
   (:mov-f2i 5 1.0 "M0") (:mov-i2f 6 1.0 "M0")
   ;; Multimedia (64-bit packed integer on I0/I1) and parallel FP (2xf32 on F0/F1)
   ((:valu :vcmp :vshift :vmul :vshuf :vperm) 2 0.5 "I0 I1")
   (:vload 6 0.5 "M0 M1") (:vstore 1 0.5 "M2 M3")))

(def-isa-cost-accessors ia64 :isas ia64 :default-model ia64-itanium2-gcc)
