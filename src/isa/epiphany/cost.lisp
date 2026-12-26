;;;; cost.lisp - Adapteva Epiphany GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Adapteva Epiphany dual-issue FP+IALU cost model from GCC
;;;; gcc/config/epiphany/epiphany.cc and epiphany.md [GCC16] *(unverified)*.
;;;; EPIPHANY-INSN-COST keeps GENERIC-CPU default so tests/golden/epiphany_cost.out
;;;; stays stable; (ARCH-COST-MODEL :epiphany) returns EPIPHANY-GCC.

(in-package :isa.epiphany)

(defarchcost epiphany-gcc :isa :epiphany
  :doc "Adapteva Epiphany dual-issue FP+IALU cost model from GCC epiphany.cc and epiphany.md [GCC16] *(unverified)*"
  :props (:source "GCC gcc/config/epiphany/epiphany.cc, epiphany.md [GCC16]"
          :dispatch 2 :gpr-regs 64 :load-use-latency 2 :mispredict 3 :taken-branch-penalty 3
          :ports ("IALU" "FPU" "MEM" "BR"))
  :soft-div (38 80)
  :rows
  (((:alu :shift :select :setcc :carry :bitmanip :mov-f2i :mov-i2f) 1 1 "IALU")
   (:bitcnt 4 4 4 "IALU") (:bitdeposit 3 3 3 "IALU") (:timestamp 2 1 "IALU")
   (:crc 10 8 8 "IALU" :gcc-soft)
   (:branch 1 1 "BR") (:load 2 1 "MEM") (:store 1 1 "MEM") (:atomic 8 8 2 "MEM")
   (:fence 4 4 "MEM") (:pause 4 4) (:libm 48 40 24 :gcc-soft)
   ((:mul :mulh :fadd :fmul :fma :fround :fcmp :cvt-i2f :cvt-f2i) 4 1 "FPU")
   (:fminmax 4 2 2 "FPU") (:frcp 16 16 10 "FPU" :gcc-soft) (:fcvt 20 20 14 :gcc-soft)
   (:fdiv32 24 24 16 "FPU" :gcc-soft) (:fdiv64 90 90 60 :gcc-soft)
   (:fsqrt32 28 28 18 "FPU" :gcc-soft) (:fsqrt64 100 100 64 :gcc-soft)))

(def-isa-cost-accessors epiphany :models-fn ep-models :model-isa-fn ep-model-isa
  :default-model generic-cpu)
