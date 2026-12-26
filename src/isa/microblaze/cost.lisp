;;;; cost.lisp - Xilinx MicroBlaze GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Xilinx/AMD MicroBlaze 5-stage soft-core RISC cost model from GCC
;;;; gcc/config/microblaze/microblaze.cc and microblaze.md [GCC16] *(unverified)*.

(in-package :isa.microblaze)

(defarchcost microblaze-gcc :isa :microblaze
  :doc "Xilinx/AMD MicroBlaze 5-stage soft-core RISC cost model from GCC microblaze.cc and microblaze.md [GCC16] *(unverified)*"
  :props (:source "GCC gcc/config/microblaze/microblaze.cc, microblaze.md [GCC16]"
          :dispatch 1 :gpr-regs 32 :load-use-latency 2 :mispredict 3 :taken-branch-penalty 2
          :ports ("ALU" "BS" "MEM" "MUL" "DIV" "FPU" "BR"))
  :rows
  (((:alu :select :setcc :carry :bitcnt :mov-f2i :mov-i2f) 1 1 "ALU")
   ((:shift :bitmanip :bitdeposit) 2 1 "BS") ((:mul :mulh) 3 1 "MUL")
   (:div32 34 34 "DIV") (:div64 78 78 60 :gcc-soft) (:branch 1 1 "BR")
   (:load 2 1 "MEM") (:store 1 1 "MEM") (:atomic 4 4 2 "MEM") (:fence 3 3 "MEM")
   (:pause 4 4) (:timestamp 4 4 "ALU")
   (:crc 10 10 8 "ALU" :gcc-soft) (:libm 56 52 32 :gcc-soft)
   ((:fadd :fmul :fround :cvt-i2f :cvt-f2i) 6 1 "FPU") (:fma 12 2 2 "FPU")
   ((:fdiv32 :frcp) 30 30 "FPU") (:fsqrt32 29 29 "FPU")
   (:fminmax 4 2 2 "FPU") (:fcmp 3 1 "FPU")
   (:fdiv64 110 110 70 :gcc-soft) (:fsqrt64 120 120 75 :gcc-soft) (:fcvt 20 20 14 :gcc-soft)))

(def-isa-cost-accessors microblaze :isas microblaze :fn-prefix mb :default-model microblaze-gcc)
