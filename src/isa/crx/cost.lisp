;;;; cost.lisp - National Semiconductor CompactRISC CRX GCC-derived CPU cost model and pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Historical GCC 4.6 gcc/config/crx/ (crx.c, crx.md) *(unverified)* cost model
;;;; for the 5-stage in-order 32-bit CompactRISC CRX core.

(in-package :isa.crx)

(defarchcost crx-gcc :isa :crx
  :doc "National Semiconductor CompactRISC CRX 32-bit historical GCC 4.6 cost model *(unverified)*"
  :props (:gcc-backend "crx" :gcc-version "4.6" :word-bits 32 :gpr-regs 16 :vector-regs 0
          :dispatch 1 :issue-width 1 :pipeline :in-order-5stage
          :load-use-latency 2 :taken-branch-penalty 1 :mispredict 1
          :has-hw-mul t :has-hw-div nil :has-fpu nil :soft-float t
          :ports ("ALU" "MAC" "LSU" "BR"))
  :soft-div (95 280)
  :soft-float (35 28 85 240 95 260 28 16)
  :rows
  (((:alu :shift :select :setcc :carry :bitcnt :bitmanip :fence :mov-f2i :mov-i2f) 1 1 "ALU")
   (:bitdeposit 3 3 3 "ALU") (:pause 2 2 "ALU") (:crc 14 14 10 :libgcc)
   ((:mul :mulh) 3 1 "MAC") (:branch 2 1 "BR")
   ((:load :timestamp) 2 1 "LSU") (:store 1 1 "LSU") (:atomic 3 3 "LSU")))

(def-isa-cost-accessors crx :isas crx :default-model crx-gcc)
