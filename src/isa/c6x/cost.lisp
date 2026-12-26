;;;; cost.lisp - TI TMS320C6000 (C6x / C674x) GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Derived from GCC gcc/config/c6x/c6x.cc, c6x.md, c64x.md and c674x.md [GCC16]
;;;; *(unverified)*: 8-way dual-cluster VLIW DSP with C64x+ packed SIMD and C674x FP.

(in-package :isa.c6x)

(defarchcost c674x-gcc :isa :c6x :src :gcc-md
  :doc "TI TMS320C674x 8-way VLIW DSP cost model derived from GCC c6x.cc/c6x.md/c64x.md/c674x.md ([GCC16] *(unverified)*)"
  :props (:source "gcc/config/c6x/c6x.cc, c6x.md, c64x.md, c674x.md"
          :issue-width 8 :in-order t :vliw t :clusters 2
          :load-delay-slots 4 :branch-delay-slots 5
          :ports (".L1" ".L2" ".S1" ".S2" ".M1" ".M2" ".D1" ".D2"))
  :rows
  (((:alu :select :mov-f2i :mov-i2f) 1 0.25 ".L1 .L2 .S1 .S2")
   ((:setcc :carry :bitcnt) 1 0.5 ".L1 .L2") ((:shift :bitmanip) 1 0.5 ".S1 .S2")
   ((:mul :bitdeposit) 2 0.5 ".M1 .M2") (:mulh 4 0.5 ".M1 .M2")
   (:div32 36 36 32 ".L1 .L2 .S1 .S2" :gcc-rtx) (:div64 72 72 64 ".L1 .L2 .S1 .S2" :gcc-rtx)
   (:branch 6 1 ".S1 .S2") (:load 5 0.5 ".D1 .D2") (:store 1 0.5 ".D1 .D2")
   (:atomic 6 4 2 ".D1 .D2" :gcc-est) (:fence 8 8 ".D1 .D2" :gcc-est)
   (:pause 1 1 ".S1 .S2" :gcc-est) (:timestamp 1 1 ".S2" :gcc-est)
   (:crc 8 4 4 ".M1 .M2" :gcc-est) (:libm 40 32 24 :gcc-est)
   ((:fadd :fround :fcvt :cvt-i2f :cvt-f2i) 4 0.5 ".L1 .L2")
   (:fmul 4 0.5 ".M1 .M2") (:fma 8 1 2 ".M1 .M2 .L1 .L2")
   (:fdiv32 16 8 8 ".S1 .S2 .M1 .M2 .L1 .L2" :gcc-rtx)
   (:fdiv64 32 18 14 ".S1 .S2 .M1 .M2 .L1 .L2" :gcc-rtx)
   (:fsqrt32 18 10 9 ".S1 .S2 .M1 .M2 .L1 .L2" :gcc-rtx)
   (:fsqrt64 36 20 16 ".S1 .S2 .M1 .M2 .L1 .L2" :gcc-rtx)
   ((:frcp :fminmax) 2 0.5 ".S1 .S2") (:fcmp 1 0.5 ".S1 .S2")
   ;; C64x+ packed SIMD (2x16 / 4x8 in 32-bit registers)
   (:valu 1 0.25 ".L1 .L2 .S1 .S2")
   ((:vshuf :vblend :vselect :vwiden) 1 0.5 ".L1 .L2 .S1 .S2")
   ((:vcmp :vshift :vextract :vinsert :vmovmsk :vtest) 1 0.5 ".S1 .S2")
   ((:vmul :vperm :vbitcnt) 2 0.5 ".M1 .M2") ((:vmul32 :vhadd :vsad) 4 0.5 ".M1 .M2")
   (:vmul64 4 1 2 ".M1 .M2" :gcc-est) (:vcvt 4 0.5 ".L1 .L2")
   (:vload 5 0.5 ".D1 .D2") (:vstore 1 0.5 ".D1 .D2")))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (def-isa-cost-accessors c6x :models-fn c6x-models :model-isa-fn c6x-model-isa
    :default-model c674x-gcc))
