;;;; cost.lisp - LoongArch instruction cost pricing and GCC-derived LA464/LA664 CPU cost models.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loongson LA464 (3A5000, 4-wide OoO) and LA664 (3A6000, 6-wide OoO) cost
;;;; models from GCC gcc/config/loongarch/loongarch-tune.h, la464.md and la664.md
;;;; [GCC16] *(unverified)*, with 128-bit LSX (:x) and 256-bit LASX (:y) vectors.

(in-package :isa.loongarch)

(defarchcost loongarch-la464-gcc :isa :loongarch :default nil
  :doc "Loongson LA464 (3A5000, 4-wide OoO, LSX/LASX) derived from GCC gcc/config/loongarch/loongarch-tune.h and la464.md [GCC16] *(unverified)*"
  :props (:source :gcc :gcc-backend "loongarch" :gcc-tune "la464"
          :issue-width 4 :in-order nil :load-use-latency 4 :mispredict 15
          :l1i-line 64 :l1d-line 64 :gpr-regs 32 :vector-regs 32
          :features ("la64" "fp" "lsx" "lasx" "crc"))
  :rows
  (((:alu :shift :setcc :carry) 1 0.25 "ALU0 ALU1 ALU2 ALU3")
   ((:select :bitcnt :bitmanip :bitdeposit) 1 0.5 "ALU0 ALU1")
   ((:mul :mulh) 4 1.0 "ALU0") (:crc 2 1.0 "ALU0")
   (:div32 12 10.0 "DIV") (:div64 22 20.0 "DIV")
   (:branch 1 0.5 "BR0 BR1") (:load 4 0.5 "MEM0 MEM1") (:store 1 0.5 "MEM0 MEM1")
   (:atomic 16 12.0 2 "MEM0") (:fence 10 10.0 "MEM0")
   (:pause 8 8.0 "SYS") (:timestamp 4 2.0 "SYS") (:libm 18 12.0 16 "FPU0")
   ((:cvt-i2f :cvt-f2i) 4 0.5 "FPU0 FPU1") ((:mov-f2i :mov-i2f) 4 1.0 "FPU0")
   ;; FP + LSX (128-bit :x) and LASX (256-bit :y) vector units
   ((:fadd :fmul :frcp :fround :fcvt :vmul :vmul32 :vcvt)
    (:x 4 0.5 1 "FPU0 FPU1" :gcc) (:y 4 0.5 1 "FPU0 FPU1" :gcc))
   (:fma (:x 5 0.5 1 "FPU0 FPU1" :gcc) (:y 5 0.5 1 "FPU0 FPU1" :gcc))
   ((:fdiv32 :fsqrt32) (:x 12 6.0 1 "FPU0 FPU1" :gcc) (:y 14 8.0 1 "FPU0 FPU1" :gcc))
   ((:fdiv64 :fsqrt64) (:x 20 10.0 1 "FPU0 FPU1" :gcc) (:y 22 14.0 1 "FPU0 FPU1" :gcc))
   ((:fminmax :vshuf :vselect :vwiden :vbitcnt)
    (:x 2 0.5 1 "FPU0 FPU1" :gcc) (:y 2 0.5 1 "FPU0 FPU1" :gcc))
   (:fcmp (:x 3 0.5 1 "FPU0 FPU1" :gcc) (:y 3 0.5 1 "FPU0 FPU1" :gcc))
   ((:valu :vcmp :vshift :vblend) (:x 1 0.5 1 "FPU0 FPU1" :gcc) (:y 1 0.5 1 "FPU0 FPU1" :gcc))
   (:vmul64 (:x 5 1.0 1 "FPU0 FPU1" :gcc) (:y 5 1.0 1 "FPU0 FPU1" :gcc))
   (:vperm (:x 3 1.0 1 "FPU0" :gcc) (:y 4 1.0 1 "FPU0" :gcc))
   ((:vextract :vinsert) (:x 4 1.0 1 "FPU0" :gcc) (:y 4 1.0 1 "FPU0" :gcc))
   (:vhadd (:x 3 1.0 1 "FPU0 FPU1" :gcc) (:y 3 1.0 1 "FPU0 FPU1" :gcc))
   (:vload (:x 5 0.5 1 "MEM0 MEM1" :gcc) (:y 5 0.5 1 "MEM0 MEM1" :gcc))
   (:vstore (:x 1 0.5 1 "MEM0 MEM1" :gcc) (:y 1 1.0 1 "MEM0 MEM1" :gcc))))

(defarchcost loongarch-la664-gcc :isa :loongarch :default t
  :doc "Loongson LA664 (3A6000, 6-wide OoO, LSX/LASX) derived from GCC gcc/config/loongarch/loongarch-tune.h and la664.md [GCC16] *(unverified)*"
  :props (:source :gcc :gcc-backend "loongarch" :gcc-tune "la664"
          :issue-width 6 :in-order nil :load-use-latency 4 :mispredict 14
          :l1i-line 64 :l1d-line 64 :gpr-regs 32 :vector-regs 32
          :features ("la64" "fp" "lsx" "lasx" "crc" "lamcas" "frecipe"))
  :rows
  (((:alu :shift :select :setcc :carry :bitmanip) 1 0.25 "ALU0 ALU1 ALU2 ALU3")
   ((:bitcnt :bitdeposit) 1 0.5 "ALU0 ALU1") ((:mul :mulh) 3 0.5 "ALU0 ALU1")
   (:crc 2 0.5 "ALU0 ALU1") (:div32 10 7.0 "DIV") (:div64 16 12.0 "DIV")
   (:branch 1 0.5 "BR0 BR1") (:load 4 0.5 "LD0 LD1") (:store 1 0.5 "ST0 ST1")
   (:atomic 14 10.0 2 "LD0") (:fence 9 9.0 "LD0")
   (:pause 8 8.0 "SYS") (:timestamp 4 2.0 "SYS") (:libm 16 10.0 16 "FPU0")
   ((:cvt-i2f :cvt-f2i) 4 0.5 "FPU0 FPU1") ((:mov-f2i :mov-i2f) 3 0.5 "FPU0 FPU1")
   ;; FP + LSX (128-bit :x) and LASX (256-bit :y) vector units
   ((:fadd :frcp :fround :fcvt :vextract :vinsert :vhadd :vcvt)
    (:x 3 0.5 1 "FPU0 FPU1" :gcc) (:y 3 0.5 1 "FPU0 FPU1" :gcc))
   ((:fmul :fma :vmul :vmul32 :vmul64)
    (:x 4 0.5 1 "FPU0 FPU1" :gcc) (:y 4 0.5 1 "FPU0 FPU1" :gcc))
   ((:fdiv32 :fsqrt32) (:x 10 5.0 1 "FPU0 FPU1" :gcc) (:y 12 6.0 1 "FPU0 FPU1" :gcc))
   ((:fdiv64 :fsqrt64) (:x 16 8.0 1 "FPU0 FPU1" :gcc) (:y 18 10.0 1 "FPU0 FPU1" :gcc))
   ((:fminmax :fcmp :vshuf :vselect :vwiden :vbitcnt)
    (:x 2 0.5 1 "FPU0 FPU1" :gcc) (:y 2 0.5 1 "FPU0 FPU1" :gcc))
   ((:valu :vcmp :vshift :vblend) (:x 1 0.5 1 "FPU0 FPU1" :gcc) (:y 1 0.5 1 "FPU0 FPU1" :gcc))
   (:vperm (:x 3 0.5 1 "FPU0 FPU1" :gcc) (:y 3 1.0 1 "FPU0 FPU1" :gcc))
   (:vload (:x 5 0.5 1 "LD0 LD1" :gcc) (:y 5 0.5 1 "LD0 LD1" :gcc))
   (:vstore (:x 1 0.5 1 "ST0 ST1" :gcc) (:y 1 0.5 1 "ST0 ST1" :gcc))))

(def-isa-cost-accessors loongarch :isas loongarch :default-model loongarch-la664-gcc)
(def-isa-cost-accessors loongarch :isas loongarch :fn-prefix la :default-model loongarch-la664-gcc)
