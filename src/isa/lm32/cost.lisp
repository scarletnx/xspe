;;;; cost.lisp - LatticeMico32 GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; LatticeMico32 6-stage FPGA soft-core RISC cost model from GCC
;;;; gcc/config/lm32/lm32.cc and lm32.md [GCC16] *(unverified)*.

(in-package :isa.lm32)

(defarchcost lm32-gcc :isa :lm32
  :doc "LatticeMico32 6-stage soft-core RISC cost model from GCC lm32.cc and lm32.md [GCC16] *(unverified)*"
  :props (:source "GCC gcc/config/lm32/lm32.cc, lm32.md [GCC16]"
          :dispatch 1 :gpr-regs 32 :load-use-latency 3 :mispredict 4 :taken-branch-penalty 3
          :ports ("ALU" "MEM" "MUL" "DIV" "BR"))
  :soft-float (32 36 68 120 72 130 24 14)
  :rows
  (((:alu :shift :select :setcc :bitmanip :timestamp :mov-f2i :mov-i2f) 1 1 "ALU")
   (:carry 2 2 2 "ALU") (:bitdeposit 4 4 4 "ALU")
   (:bitcnt 10 10 10 "ALU" :gcc-soft) (:crc 10 10 8 "ALU" :gcc-soft)
   (:mul 3 1 "MUL") (:mulh 12 10 8 "MUL" :gcc-soft)
   (:div32 34 34 "DIV") (:div64 76 76 60 :gcc-soft)
   (:branch 1 1 "BR") (:load 3 1 "MEM") (:store 1 1 "MEM")
   (:atomic 4 4 2 "MEM") (:fence 4 4 "MEM") (:pause 4 4)))

(def-isa-cost-accessors lm32 :isas lm32 :default-model lm32-gcc)
