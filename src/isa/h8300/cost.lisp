;;;; cost.lisp - Hitachi/Renesas H8/300 family GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hitachi/Renesas H8/300H / H8S / H8SX CISC MCU cost model from GCC
;;;; gcc/config/h8300/h8300.cc and h8300.md [GCC16] *(unverified)*.

(in-package :isa.h8300)

(defarchcost h8300-gcc :isa :h8300
  :doc "Hitachi/Renesas H8/300H / H8S / H8SX CISC MCU GCC cost model [GCC16] *(unverified)*"
  :props (:gcc-backend "h8300" :word-bits 32 :gpr-regs 8 :vector-regs 0
          :dispatch 1 :issue-width 1 :pipeline :in-order-cisc
          :load-use-latency 2 :taken-branch-penalty 1 :mispredict 1
          :has-hw-mul t :has-hw-div t :has-fpu nil :soft-float t
          :ports ("ALU" "MUL" "DIV" "LSU" "BR"))
  :soft-float (48 42 115 340 130 370 42 22)
  :rows
  (((:alu :shift :carry :bitmanip :fence :mov-f2i :mov-i2f) 1 1 "ALU")
   (:select 3 3 2 "ALU") (:setcc 2 2 2 "ALU") (:pause 2 2 "ALU") (:bitdeposit 12 12 8 "ALU")
   (:mul 4 4 "MUL") (:mulh 6 6 "MUL") (:div32 20 20 "DIV") (:div64 220 220 65 :libgcc)
   (:branch 2 2 "BR") ((:load :store :timestamp) 2 2 "LSU") (:atomic 4 4 "LSU")
   (:bitcnt 22 22 14 :libgcc) (:crc 18 18 12 :libgcc)))

(def-isa-cost-accessors h8300 :models-fn h8300-models :model-isa-fn h8300-model-isa
  :default-model h8300-gcc)
