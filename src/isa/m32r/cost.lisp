;;;; cost.lisp - Renesas M32R/M32R2 GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Mitsubishi/Renesas M32R/M32RX/M32R2 dual-issue (O/S-pipe) RISC+DSP cost model
;;;; from GCC gcc/config/m32r/m32r.cc and m32r.md [GCC16] *(unverified)*.

(in-package :isa.m32r)

(defarchcost m32r-gcc :isa :m32r
  :doc "Renesas M32R/M32R2 dual-issue 16-bit-pair RISC cost model from GCC m32r.cc and m32r.md [GCC16] *(unverified)*"
  :props (:source "GCC gcc/config/m32r/m32r.cc, m32r.md [GCC16]"
          :dispatch 2 :gpr-regs 16 :load-use-latency 3 :mispredict 3 :taken-branch-penalty 2
          :ports ("O" "S"))
  :soft-float (30 34 64 116 68 124 22 12)
  :rows
  (((:alu :select :setcc :mov-f2i :mov-i2f) 1 0.5 "O S") (:branch 1 1 "O S")
   ((:shift :carry :bitmanip) 1 1 "O") ((:mul :mulh) 3 3 "O")
   (:div32 37 37 "O") (:div64 84 84 64 :gcc-soft)
   (:bitcnt 6 6 6 "O S" :gcc-soft) (:bitdeposit 3 3 3 "O S")
   (:crc 10 8 8 "O S" :gcc-soft) (:timestamp 4 4 "O")
   (:load 3 1 "S") (:store 1 1 "S") (:atomic 4 4 "S") (:fence 3 3 "S") (:pause 4 4)))

(def-isa-cost-accessors m32r :isas m32r :default-model m32r-gcc)
