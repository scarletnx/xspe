;;;; cost.lisp - Axis CRIS GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Axis CRIS v32 (ETRAX FS) cycle cost model from GCC gcc/config/cris/cris.cc
;;;; and cris.md [GCC16] *(unverified)*.

(in-package :isa.cris)

(defarchcost cris-gcc :isa :cris
  :doc "Axis CRIS v32 32-bit RISC cost model from GCC cris.cc and cris.md [GCC16] *(unverified)*"
  :props (:source "GCC gcc/config/cris/cris.cc, cris.md [GCC16]"
          :dispatch 1 :gpr-regs 16 :load-use-latency 2 :mispredict 2 :taken-branch-penalty 0
          :ports ("ALU" "MEM" "MUL" "BR"))
  :soft-div (36 80)
  :soft-float (28 32 60 110 64 120 22 12)
  :rows
  (((:alu :shift :select :setcc :carry :bitcnt :bitmanip :mov-f2i :mov-i2f) 1 1 "ALU")
   (:mul 1 1 "MUL") (:mulh 2 1 2 "MUL")
   (:bitdeposit 3 3 3 "ALU") (:timestamp 4 4 "ALU") (:crc 10 10 8 "ALU" :gcc-soft)
   (:branch 1 1 "BR") (:load 2 1 "MEM") (:store 1 1 "MEM")
   (:atomic 8 8 4 "MEM" :gcc-soft) (:fence 4 4 "MEM") (:pause 4 4)))

(def-isa-cost-accessors cris :isas cris :default-model cris-gcc)
