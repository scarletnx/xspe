;;;; cost.lisp - Panasonic AM33/MN10300 GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Matsushita/Panasonic AM33/AM33-2/MN10300 cost model from GCC
;;;; gcc/config/mn10300/mn10300.cc and mn10300.md [GCC16] *(unverified)*.
;;;; MN10300-INSN-COST keeps GENERIC-CPU default so tests/golden/mn10300_cost.out
;;;; stays stable; (ARCH-COST-MODEL :mn10300) returns MN10300-GCC.

(in-package :isa.mn10300)

(defarchcost mn10300-gcc :isa :mn10300
  :doc "Panasonic AM33/AM33-2/MN10300 cost model from GCC mn10300.cc and mn10300.md [GCC16] *(unverified)*"
  :props (:source "GCC gcc/config/mn10300/mn10300.cc, mn10300.md [GCC16]"
          :dispatch 2 :gpr-regs 16 :load-use-latency 2 :mispredict 4 :taken-branch-penalty 2
          :ports ("ALU" "MEM" "MUL" "FPU" "BR"))
  :rows
  (((:alu :shift :select :setcc :carry :bitcnt :bitmanip) 1 1 "ALU")
   (:bitdeposit 3 3 3 "ALU") (:timestamp 4 4 "ALU") (:crc 10 8 8 "ALU" :gcc-soft)
   ((:mul :mulh) 3 1 "MUL") (:div32 38 38 "MUL") (:div64 84 84 64 :gcc-soft)
   (:branch 1 1 "BR") (:load 2 1 "MEM") (:store 1 1 "MEM")
   (:atomic 4 4 "MEM") (:fence 3 3 "MEM") (:pause 4 4) (:libm 44 36 22 :gcc-soft)
   ((:fadd :fmul :fround :fcvt :cvt-i2f :cvt-f2i) 4 1 "FPU") (:fma 5 1 "FPU") (:frcp 6 2 "FPU")
   (:fminmax 3 1 "FPU") (:fcmp 2 1 "FPU") ((:mov-f2i :mov-i2f) 2 1 "ALU FPU")
   (:fdiv32 16 16 "FPU") (:fdiv64 30 30 "FPU") (:fsqrt32 18 18 "FPU") (:fsqrt64 32 32 "FPU")))

(def-isa-cost-accessors mn10300 :models-fn mn-models :model-isa-fn mn-model-isa
  :default-model generic-cpu)
