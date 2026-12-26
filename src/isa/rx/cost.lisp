;;;; cost.lisp - Renesas RX GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Renesas RX 5-stage 32-bit CISC MCU with SP FPU cost model from GCC
;;;; gcc/config/rx/rx.cc and rx.md [GCC16] *(unverified)*.

(in-package :isa.rx)

(defarchcost rx-gcc :isa :rx
  :doc "Renesas RX 32-bit 5-stage pipeline with hardware SP FPU GCC cost model [GCC16] *(unverified)*"
  :props (:gcc-backend "rx" :word-bits 32 :gpr-regs 16 :vector-regs 0
          :dispatch 1 :issue-width 1 :pipeline :in-order-5stage
          :load-use-latency 2 :taken-branch-penalty 2 :mispredict 2
          :has-hw-mul t :has-hw-div t :has-fpu :single :soft-float nil
          :ports ("ALU" "MUL" "DIV" "FPU" "LSU" "BR"))
  :rows
  (((:alu :shift :select :setcc :carry :bitmanip :fence :mov-f2i :mov-i2f) 1 1 "ALU")
   (:pause 2 2 "ALU") (:bitdeposit 3 3 3 "ALU") (:mul 1 1 "MUL") (:mulh 2 2 "MUL")
   (:div32 18 18 "DIV") (:div64 140 140 45 :libgcc) (:branch 3 1 "BR")
   ((:load :timestamp) 2 1 "LSU") (:store 1 1 "LSU") (:atomic 3 3 "LSU")
   (:bitcnt 12 12 8 :libgcc) (:crc 14 14 10 :libgcc) (:libm 90 90 35 :libgcc)
   ((:fadd :fmul) 4 1 "FPU") (:fma 8 2 2 "FPU") ((:fdiv32 :fsqrt32 :frcp) 16 16 "FPU")
   ((:fround :cvt-i2f :cvt-f2i) 2 1 "FPU") (:fminmax 4 2 2 "FPU") (:fcmp 1 1 "FPU")
   (:fdiv64 220 220 95 :libgcc) (:fsqrt64 240 240 105 :libgcc) (:fcvt 30 30 18 :libgcc)))

(def-isa-cost-accessors rx :models-fn rx-models :model-isa-fn rx-model-isa :default-model rx-gcc)
