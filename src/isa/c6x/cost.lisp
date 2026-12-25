;;;; cost.lisp - TI TMS320C6000 (C6x) GCC-derived CPU cost models and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; GCC -march models for TI TMS320C6000 (c62x, c64x, c64x+, c67x, c67x+, c674x)
;;;; derived from GCC gcc/config/c6x/c6x.cc, c6x.md, c64x.md and c674x.md [GCC16] *(unverified)*.

(in-package :isa.c6x)

(defmacro define-c6x-gcc-models (&body specs)
  `(progn
     ,@(loop for (name cpu arch doc . kw) in specs
             collect
             (destructuring-bind (&key (regs 64) (mul 2) (mulh 4) simd fpu (fa 4)
                                       soft-float feat default)
                 kw
               `(defarchcost ,name :isa :c6x :default ,default :src :gcc-md
                  :doc ,(format nil "~A derived from GCC gcc/config/c6x/c6x.cc [GCC16] *(unverified)*" doc)
                  :props (:source :gcc :priority :gcc :gcc-backend "c6x"
                          :gcc-cpu ,cpu :gcc-tune ,cpu :arch ,arch
                          :issue-width 8 :in-order t :vliw t :clusters 2
                          :gpr-regs ,regs :load-use-latency 5 :load-delay-slots 4 :branch-delay-slots 5
                          :ports (".L1" ".L2" ".S1" ".S2" ".M1" ".M2" ".D1" ".D2")
                          :cpu-features ,feat :features ,feat)
                  ,@(when soft-float `(:soft-float ,soft-float))
                  :rows
                  (((:alu :select :mov-f2i :mov-i2f) 1 0.25 ".L1 .L2 .S1 .S2")
                   ((:setcc :carry :bitcnt) 1 0.5 ".L1 .L2")
                   ((:shift :bitmanip) 1 0.5 ".S1 .S2")
                   ((:mul :bitdeposit) ,mul 0.5 ".M1 .M2") (:mulh ,mulh 0.5 ".M1 .M2")
                   (:div32 36 36 32 ".L1 .L2 .S1 .S2" :gcc-rtx)
                   (:div64 72 72 64 ".L1 .L2 .S1 .S2" :gcc-rtx)
                   (:branch 6 1 ".S1 .S2") (:load 5 0.5 ".D1 .D2") (:store 1 0.5 ".D1 .D2")
                   (:atomic 6 4 2 ".D1 .D2" :gcc-est) (:fence 8 8 ".D1 .D2" :gcc-est)
                   (:pause 1 1 ".S1 .S2" :gcc-est) (:timestamp 1 1 ".S2" :gcc-est)
                   (:crc 8 4 4 ".M1 .M2" :gcc-est)
                   ,@(when fpu
                       `((:libm 40 32 24 :gcc-est)
                         ((:fadd :fround :fcvt :cvt-i2f :cvt-f2i) ,fa 0.5 ".L1 .L2")
                         (:fmul ,fa 0.5 ".M1 .M2") (:fma ,(* 2 fa) 1 2 ".M1 .M2 .L1 .L2")
                         (:fdiv32 16 8 8 ".S1 .S2 .M1 .M2 .L1 .L2" :gcc-rtx)
                         (:fdiv64 32 18 14 ".S1 .S2 .M1 .M2 .L1 .L2" :gcc-rtx)
                         (:fsqrt32 18 10 9 ".S1 .S2 .M1 .M2 .L1 .L2" :gcc-rtx)
                         (:fsqrt64 36 20 16 ".S1 .S2 .M1 .M2 .L1 .L2" :gcc-rtx)
                         ((:frcp :fminmax) 2 0.5 ".S1 .S2") (:fcmp 1 0.5 ".S1 .S2")))
                   ,@(when simd
                       `((:valu 1 0.25 ".L1 .L2 .S1 .S2")
                         ((:vshuf :vblend :vselect :vwiden) 1 0.5 ".L1 .L2 .S1 .S2")
                         ((:vcmp :vshift :vextract :vinsert :vmovmsk :vtest) 1 0.5 ".S1 .S2")
                         ((:vmul :vperm :vbitcnt) 2 0.5 ".M1 .M2")
                         ((:vmul32 :vhadd :vsad) 4 0.5 ".M1 .M2")
                         (:vmul64 4 1 2 ".M1 .M2" :gcc-est) (:vcvt ,fa 0.5 ".L1 .L2")
                         (:vload 5 0.5 ".D1 .D2") (:vstore 1 0.5 ".D1 .D2")))))))))

(define-c6x-gcc-models
  (c62x-gcc "c62x" "c62x" "TI TMS320C62x 8-way fixed-point VLIW DSP"
   :regs 32 :mul 2 :mulh 6 :soft-float (28 32 56 104 62 116 22 12)
   :feat ("c62x"))
  (c64x-gcc "c64x" "c64x" "TI TMS320C64x 8-way fixed-point + SIMD VLIW DSP"
   :regs 64 :mul 2 :mulh 6 :simd t :soft-float (26 30 54 100 60 112 20 12)
   :feat ("c62x" "c64x" "simd"))
  (c64xp-gcc "c64x+" "c64x+" "TI TMS320C64x+ 8-way fixed-point + SIMD + mpy32 VLIW DSP"
   :regs 64 :mul 2 :mulh 4 :simd t :soft-float (24 28 52 96 58 108 20 12)
   :feat ("c62x" "c64x" "c64x+" "simd" "mpy32"))
  (c67x-gcc "c67x" "c67x" "TI TMS320C67x 8-way floating-point VLIW DSP"
   :regs 32 :mul 2 :mulh 6 :fpu t :fa 4
   :feat ("c62x" "c67x" "fpu"))
  (c67xp-gcc "c67x+" "c67x+" "TI TMS320C67x+ 8-way enhanced floating-point VLIW DSP"
   :regs 64 :mul 2 :mulh 5 :fpu t :fa 4
   :feat ("c62x" "c67x" "c67x+" "fpu"))
  (c674x-gcc "c674x" "c674x" "TI TMS320C674x 8-way fixed+floating+SIMD VLIW DSP"
   :regs 64 :mul 2 :mulh 4 :simd t :fpu t :fa 4 :default t
   :feat ("c62x" "c64x" "c64x+" "c67x" "c67x+" "c674x" "simd" "mpy32" "fpu")))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (def-isa-cost-accessors c6x :models-fn c6x-models :model-isa-fn c6x-model-isa
    :default-model c674x-gcc))
