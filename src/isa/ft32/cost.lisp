;;;; cost.lisp - FTDI FT32 GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; FTDI FT32 (FT90x/FT93x) 32-bit Harvard RISC MCU cost model from GCC
;;;; gcc/config/ft32/ft32.cc and ft32.md [GCC16] *(unverified)*.

(in-package :isa.ft32)

(defarchcost ft32-gcc :isa :ft32
  :doc "FTDI FT32 32-bit Harvard RISC MCU GCC cost model [GCC16] *(unverified)*"
  :props (:gcc-backend "ft32" :word-bits 32 :gpr-regs 32 :vector-regs 0
          :dispatch 1 :issue-width 1 :pipeline :in-order
          :load-use-latency 2 :taken-branch-penalty 1 :mispredict 1
          :has-hw-mul t :has-hw-div t :has-fpu nil :soft-float t
          :ports ("ALU" "FFU" "LSU" "BR"))
  :soft-float (36 28 75 240 95 260 30 16)
  :rows
  (((:alu :shift :bitmanip :bitdeposit :fence :pause :mov-f2i :mov-i2f) 1 1 "ALU")
   (:select 3 3 2 "ALU") ((:setcc :carry) 2 2 2 "ALU")
   (:mul 3 3 "FFU") (:mulh 4 4 "FFU") (:div32 34 34 "FFU") (:div64 160 160 45 :libgcc)
   (:branch 2 2 "BR") ((:load :store :timestamp) 2 2 "LSU") (:atomic 3 3 "LSU")
   (:bitcnt 16 16 10 :libgcc) (:crc 16 16 12 :libgcc)))

(def-isa-cost-accessors ft32 :isas ft32 :default-model ft32-gcc :unit-offset 500)
