;;;; cost.lisp - TI MSP430 / MSP430X GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; TI MSP430/MSP430X 16-bit orthogonal MCU cost model from GCC
;;;; gcc/config/msp430/msp430.cc and msp430.md [GCC16] *(unverified)*.

(in-package :isa.msp430)

(defarchcost msp430-gcc :isa :msp430
  :doc "TI MSP430 / MSP430X 16-bit orthogonal MCU GCC cost model [GCC16] *(unverified)*"
  :props (:gcc-backend "msp430" :word-bits 16 :gpr-regs 16 :vector-regs 0
          :dispatch 1 :issue-width 1 :pipeline :in-order-nonpipelined
          :load-use-latency 3 :taken-branch-penalty 1 :mispredict 1
          :has-hw-mul :peripheral :has-hw-div nil :has-fpu nil :soft-float t
          :ports ("ALU" "LSU" "BR"))
  :soft-div (260 900)
  :soft-float (90 100 300 950 320 1000 80 32)
  :rows
  (((:alu :shift :carry :bitmanip :fence :pause) 1 1 "ALU")
   (:select 3 3 2 "ALU") ((:setcc :mov-f2i :mov-i2f) 2 2 2 "ALU")
   (:mul 12 12 6 "LSU") (:mulh 16 16 8 "LSU") (:branch 2 2 "BR")
   ((:load :timestamp) 3 3 "LSU") ((:store :atomic) 4 4 "LSU")
   (:bitcnt 24 24 14 :libgcc) (:bitdeposit 28 28 16 :libgcc) (:crc 16 16 10 :libgcc)))

(def-isa-cost-accessors msp430 :isas msp430 :default-model msp430-gcc)
