;;;; cost.lisp - Motorola 680x0 (68020/68040/68060) GCC-derived CPU cost models and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Derived from GCC gcc/config/m68k/m68k.cc, m68k.md and cf.md [GCC16] *(unverified)*:
;;;; M68020-GCC (+68881/68882 FPU), M68040-GCC (default for :m68k), M68060-GCC (dual-issue).
;;;; M68K-INSN-COST / M68K-INSN-COST-UNITS keep their (m insn &optional model) signature.

(in-package :isa.m68k)

(defarchcost m68020-gcc :isa :m68k :default nil :src :gcc-rtx
  :doc "Motorola 68020/68030 + 68881/68882 FPU cost model derived from GCC m68k.cc/m68k.md ([GCC16] *(unverified)*)"
  :props (:source "gcc/config/m68k/m68k.cc, m68k.md"
          :issue-width 1 :in-order t :pipeline-stages 3 :ports ("ALU" "EA" "FPU"))
  :rows
  (((:alu :carry) 2 2 "ALU") ((:shift :setcc) 4 4 "ALU") (:select 4 4 2 "ALU" :gcc-est)
   (:mul 28 28 "ALU") (:mulh 44 44 "ALU") (:div32 78 78 "ALU") (:div64 90 90 "ALU")
   ((:bitcnt :bitdeposit) 12 12 "ALU") (:bitmanip 8 8 "ALU") (:branch 6 6 "ALU")
   ((:load :store) 4 4 "EA") (:atomic 14 14 "EA") (:fence 10 10 "EA" :gcc-est)
   (:pause 4 4 "ALU" :gcc-est) (:timestamp 12 12 "ALU" :gcc-est)
   (:crc 24 20 8 "ALU" :gcc-est) (:libm 120 110 24 :gcc-est)
   (:fadd 51 48 "FPU") (:fmul 71 68 "FPU") (:fma 122 116 2 "FPU" :gcc-est)
   ((:fdiv32 :fdiv64) 103 100 "FPU") (:frcp 103 100 "FPU" :gcc-est) ((:fsqrt32 :fsqrt64) 107 104 "FPU")
   (:fround 55 52 "FPU") (:fminmax 56 52 2 "FPU" :gcc-est) (:fcmp 33 30 "FPU") (:fcvt 36 34 "FPU")
   (:cvt-i2f 44 42 "FPU") (:cvt-f2i 52 50 "FPU") ((:mov-f2i :mov-i2f) 24 22 "FPU")))

(defarchcost m68040-gcc :isa :m68k :default t :src :gcc-rtx
  :doc "Motorola 68040 6-stage pipelined CISC + on-chip FPU cost model derived from GCC m68k.cc/m68k.md ([GCC16] *(unverified)*)"
  :props (:source "gcc/config/m68k/m68k.cc, m68k.md"
          :issue-width 1 :in-order t :pipeline-stages 6 :ports ("IU" "EA" "FPU"))
  :rows
  (((:alu :carry) 1 1 "IU") ((:shift :setcc :branch) 2 2 "IU") (:select 3 2 2 "IU" :gcc-est)
   (:mul 16 16 "IU") (:mulh 20 20 "IU") (:div32 44 44 "IU") (:div64 46 46 "IU")
   (:bitcnt 7 7 "IU") (:bitmanip 5 5 "IU") (:bitdeposit 8 8 "IU")
   (:load 2 1 "EA") (:store 1 1 "EA") (:atomic 10 10 "EA") (:fence 8 8 "EA" :gcc-est)
   (:pause 3 3 "IU" :gcc-est) (:timestamp 8 8 "IU" :gcc-est)
   (:crc 16 14 6 "IU" :gcc-est) (:libm 64 56 24 :gcc-est)
   ((:fadd :fcmp :fcvt :mov-f2i :mov-i2f) 3 3 "FPU") (:fmul 5 5 "FPU") (:fma 8 8 2 "FPU" :gcc-est)
   ((:fdiv32 :fdiv64) 38 38 "FPU") (:frcp 38 38 "FPU" :gcc-est) ((:fsqrt32 :fsqrt64) 103 103 "FPU")
   ((:fround :cvt-i2f :cvt-f2i) 4 4 "FPU") (:fminmax 6 6 2 "FPU" :gcc-est)))

(defarchcost m68060-gcc :isa :m68k :default nil :src :gcc-rtx
  :doc "Motorola 68060 dual-issue superscalar (pOEP/sOEP) + pipelined FPU cost model derived from GCC m68k.cc/m68k.md ([GCC16] *(unverified)*)"
  :props (:source "gcc/config/m68k/m68k.cc, m68k.md"
          :issue-width 2 :in-order t :pipeline-stages 10 :ports ("pOEP" "sOEP" "FPU"))
  :rows
  (((:alu :shift :load) 1 0.5 "pOEP sOEP") (:select 2 1 2 "pOEP sOEP" :gcc-est)
   ((:setcc :carry :branch :store) 1 1 "pOEP") (:mul 2 2 "pOEP")
   (:mulh 36 36 20 "pOEP") (:div32 22 22 "pOEP") (:div64 48 48 24 "pOEP")
   ((:bitcnt :bitdeposit) 6 6 "pOEP") (:bitmanip 4 4 "pOEP") (:atomic 10 10 "pOEP")
   ((:fence :timestamp) 6 6 "pOEP" :gcc-est) (:pause 2 2 "pOEP" :gcc-est)
   (:crc 12 10 6 "pOEP" :gcc-est) (:libm 48 40 24 :gcc-est)
   ((:fadd :fmul :fround :fcvt :cvt-i2f :cvt-f2i) 3 1 "FPU") (:fma 6 2 2 "FPU" :gcc-est)
   ((:fdiv32 :fdiv64) 37 37 "FPU") (:frcp 37 37 "FPU" :gcc-est) ((:fsqrt32 :fsqrt64) 68 68 "FPU")
   (:fminmax 4 2 2 "FPU" :gcc-est) (:fcmp 1 1 "FPU") ((:mov-f2i :mov-i2f) 2 1 "FPU")))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun m68k-cost-model-for (m)
    "Select the registered GCC-derived 680x0 cost model matching CPU model M."
    (let ((k (if (symbolp m) (intern (symbol-name m) :keyword) m)))
      (case k
        ((:m68060 :m68ec060 :m68lc060) 'm68060-gcc)
        ((:m68040 :m68ec040 :m68lc040) 'm68040-gcc)
        (otherwise 'm68020-gcc))))

  (defun m68k-insn-cost (m insn &optional model)
    "-> the cost entry of instruction INSN of model M under MODEL (default matches M)."
    (let ((i (if (symbolp insn)
                 (find insn (isa-insn-list (m68k-model-isa m)) :key #'insn-name)
                 insn))
          (cm (or model (m68k-cost-model-for m))))
      (when (and i (insn-body i))
        (let ((core::*isa-context* (insn-isa i)))
          (cost-sem-entry (insn-body i) cm (insn-isa i) i)))))

  (defun m68k-insn-cost-units (m insn &optional model)
    "INSN's price in model M as the matcher sums it (COST-UNITS); nil without semantics."
    (let ((e (m68k-insn-cost m insn model)))
      (and e (cost-units e)))))
