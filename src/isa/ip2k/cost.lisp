;;;; cost.lisp - Ubicom IP2K GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Historical GCC 4.2 gcc/config/ip2k/ (ip2k.c, ip2k.md) *(unverified)* cost
;;;; model for the Ubicom IP2022 8-bit Harvard RISC network processor.

(in-package :isa.ip2k)

(defarchcost ip2k-gcc :isa :ip2k
  :doc "Ubicom IP2022 8-bit Harvard RISC network processor historical GCC 4.2 cost model *(unverified)*"
  :props (:gcc-backend "ip2k" :gcc-version "4.2" :word-bits 8 :gpr-regs 1 :vector-regs 0
          :dispatch 1 :issue-width 1 :pipeline :in-order-3stage
          :load-use-latency 1 :taken-branch-penalty 1 :mispredict 1
          :has-hw-mul t :has-hw-div nil :has-fpu nil :soft-float t
          :ports ("ALU" "MUL" "LSU" "BR"))
  :soft-div (650 2000)
  :soft-float (140 130 480 1600 500 1700 125 45)
  :rows
  (((:alu :shift :carry :bitmanip :fence :pause) 1 1 "ALU")
   (:select 3 3 2 "ALU") (:setcc 2 2 2 "ALU") ((:mov-f2i :mov-i2f) 4 4 4 "ALU") (:crc 12 12 10 "ALU")
   ((:mul :mulh) 1 1 "MUL") (:branch 2 2 "BR")
   ((:load :store :timestamp) 1 1 "LSU") (:atomic 2 2 "LSU")
   (:bitcnt 20 20 14 :libgcc) (:bitdeposit 24 24 16 :libgcc)))

(def-isa-cost-accessors ip2k :isas ip2k :default-model ip2k-gcc)
