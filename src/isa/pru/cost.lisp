;;;; cost.lisp - TI PRU GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; TI PRU-ICSS 32-bit deterministic real-time RISC cost model from GCC
;;;; gcc/config/pru/pru.cc and pru.md [GCC16] *(unverified)*.

(in-package :isa.pru)

(defarchcost pru-gcc :isa :pru
  :doc "TI PRU-ICSS 32-bit deterministic real-time RISC GCC cost model [GCC16] *(unverified)*"
  :props (:gcc-backend "pru" :word-bits 32 :gpr-regs 32 :vector-regs 0
          :dispatch 1 :issue-width 1 :pipeline :deterministic-nonpipelined
          :load-use-latency 2 :taken-branch-penalty 0 :mispredict 0
          :has-hw-mul t :has-hw-div nil :has-fpu nil :soft-float t
          :ports ("ALU" "MAC" "LSU" "XFR" "BR"))
  :soft-div (110 320)
  :soft-float (40 32 95 260 105 280 34 18)
  :rows
  (((:alu :shift :carry :bitcnt :bitmanip :fence :pause :mov-f2i :mov-i2f) 1 1 "ALU")
   ((:select :setcc) 2 2 2 "ALU") (:bitdeposit 3 3 3 "ALU") (:crc 16 16 12 :libgcc)
   (:mul 1 1 "MAC") (:mulh 2 2 2 "MAC") (:branch 1 1 "BR") (:atomic 1 1 "XFR")
   ((:load :store :timestamp) 2 2 "LSU")))

(def-isa-cost-accessors pru :isas pru :default-model pru-gcc :unit-offset 500)
