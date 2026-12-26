;;;; cost.lisp - Fujitsu FR / FR30 / FR60 GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Fujitsu FR30/FR60 5-stage 32-bit RISC cost model from GCC
;;;; gcc/config/fr30/fr30.cc and fr30.md [GCC16] *(unverified)*.

(in-package :isa.fr)

(defarchcost fr-gcc :isa :fr
  :doc "Fujitsu FR30/FR60 32-bit RISC cost model from GCC fr30.cc and fr30.md [GCC16] *(unverified)*"
  :props (:source "GCC gcc/config/fr30/fr30.cc, fr30.md [GCC16]"
          :dispatch 1 :gpr-regs 16 :load-use-latency 2 :mispredict 2 :taken-branch-penalty 1
          :ports ("ALU" "MEM" "MUL" "BR"))
  :soft-float (30 36 68 120 72 130 24 14)
  :rows
  (((:alu :shift :select :setcc :carry :mov-f2i :mov-i2f) 1 1 "ALU")
   (:bitmanip 2 2 "ALU") (:bitdeposit 4 4 4 "ALU") (:timestamp 4 4 "ALU")
   (:bitcnt 10 10 10 "ALU" :gcc-soft) (:crc 10 10 8 "ALU" :gcc-soft)
   (:mul 5 5 "MUL") (:mulh 3 3 "MUL") (:div32 36 36 35 "ALU") (:div64 84 84 64 :gcc-soft)
   (:branch 2 1 "BR") (:load 2 1 "MEM") (:store 1 1 "MEM")
   (:atomic 4 4 "MEM") (:fence 2 2 "MEM") (:pause 4 4)))

(def-isa-cost-accessors fr :isas fr :default-model fr-gcc)
