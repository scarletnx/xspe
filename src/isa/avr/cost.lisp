;;;; cost.lisp - AVR GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; 8-bit Harvard AVR (AVRe/AVR5/XMEGA) cycle cost model from GCC
;;;; gcc/config/avr/avr.cc and avr.md [GCC16] *(unverified)*.

(in-package :isa.avr)

(defarchcost avr-gcc :isa :avr
  :doc "Atmel/Microchip 8-bit Harvard AVR (AVRe/AVR5) GCC cost model [GCC16] *(unverified)*"
  :props (:gcc-backend "avr" :word-bits 8 :gpr-regs 32 :vector-regs 0
          :dispatch 1 :issue-width 1 :pipeline :in-order-2stage
          :load-use-latency 2 :taken-branch-penalty 1 :mispredict 1
          :has-hw-mul t :has-hw-div nil :has-fpu nil :soft-float t
          :ports ("ALU" "MUL" "LSU" "BR"))
  :soft-div (600 1800)
  :soft-float (120 140 420 1400 450 1500 110 40)
  :rows
  (((:alu :shift :carry :bitmanip :fence :pause) 1 1 "ALU")
   (:select 3 3 3 "ALU") (:setcc 2 2 2 "ALU") ((:mov-f2i :mov-i2f) 4 4 4 "ALU")
   ((:mul :mulh) 2 2 "MUL") (:branch 2 2 "BR")
   ((:load :store :atomic :timestamp) 2 2 "LSU")
   (:bitcnt 16 16 12 :libgcc) (:bitdeposit 24 24 18 :libgcc) (:crc 20 20 14 :libgcc)))

(def-isa-cost-accessors avr :isas avr :default-model avr-gcc)
