;;;; cost.lisp - National Semiconductor NS32000 instruction cost pricing and GCC-derived NS32532 cost model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Registers the declarative historical GCC-derived NS32000 cost model
;;;; NS32K-532-GCC via DEFARCHCOST (without clobbering *COST-CPU*), modelling
;;;; the National Semiconductor NS32532 (4-stage pipelined CISC with on-chip
;;;; caches/MMU and NS32381 IEEE 754 FPU) from historical GCC 3.4
;;;; gcc/config/ns32k/ns32k.c, ns32k.h and ns32k.md *(unverified)*.

(in-package :isa.ns32k)

(defarchcost ns32k-532-gcc :isa :ns32k :unit :cycle
  :doc "National Semiconductor NS32532 + NS32381 FPU (4-stage pipelined CISC) derived from historical GCC 3.4 gcc/config/ns32k/ *(unverified)*"
  :props (:source :gcc :gcc-backend "ns32k" :gcc-tune "ns32532" :gcc-version "3.4"
          :issue-width 1 :in-order t :load-use-latency 3 :mispredict 5
          :l1i-line 16 :l1d-line 16 :gpr-regs 8 :vector-regs 0
          :features ("ns32532" "ns32381"))
  :rows
  ((:alu        (:x 2   2.0  1 "ALU"    :gcc))
   (:shift      (:x 3   3.0  1 "ALU"    :gcc))
   (:mul        (:x 16  16.0 1 "ALU"    :gcc))
   (:mulh       (:x 20  20.0 1 "ALU"    :gcc))
   (:div32      (:x 44  44.0 1 "ALU"    :gcc))
   (:div64      (:x 80  80.0 2 "ALU"    :gcc))
   (:select     (:x 3   3.0  1 "ALU"    :gcc))
   (:setcc      (:x 3   3.0  1 "ALU"    :gcc))
   (:carry      (:x 2   2.0  1 "ALU"    :gcc))
   (:bitcnt     (:x 6   6.0  1 "ALU"    :gcc))
   (:bitmanip   (:x 5   5.0  1 "ALU"    :gcc))
   (:bitdeposit (:x 6   6.0  1 "ALU"    :gcc))
   (:branch     (:x 3   3.0  1 "BR"     :gcc))
   (:load       (:x 3   2.0  1 "MEM"    :gcc))
   (:store      (:x 2   2.0  1 "MEM"    :gcc))
   (:atomic     (:x 18  18.0 2 "MEM"    :gcc))
   (:fence      (:x 10  10.0 1 "SYS"    :gcc))
   (:pause      (:x 6   6.0  1 "SYS"    :gcc))
   (:timestamp  (:x 12  12.0 1 "SYS"    :gcc))
   (:crc        (:x 16  16.0 4 "ALU"    :gcc))
   (:libm       (:x 60  50.0 16 "FPU"   :gcc))
   (:fadd       (:x 18  16.0 1 "FPU"    :gcc))
   (:fmul       (:x 20  18.0 1 "FPU"    :gcc))
   (:fma        (:x 38  34.0 2 "FPU"    :gcc))
   (:fdiv32     (:x 45  45.0 1 "FPU"    :gcc))
   (:fdiv64     (:x 65  65.0 1 "FPU"    :gcc))
   (:fsqrt32    (:x 75  75.0 2 "FPU"    :gcc))
   (:fsqrt64    (:x 95  95.0 2 "FPU"    :gcc))
   (:frcp       (:x 45  45.0 1 "FPU"    :gcc))
   (:fround     (:x 18  16.0 1 "FPU"    :gcc))
   (:fminmax    (:x 18  16.0 1 "FPU"    :gcc))
   (:fcmp       (:x 14  12.0 1 "FPU"    :gcc))
   (:fcvt       (:x 16  14.0 1 "FPU"    :gcc))
   (:cvt-i2f    (:x 18  16.0 1 "FPU"    :gcc))
   (:cvt-f2i    (:x 20  18.0 1 "FPU"    :gcc))
   (:mov-f2i    (:x 10  10.0 1 "FPU"    :gcc))
   (:mov-i2f    (:x 10  10.0 1 "FPU"    :gcc))))

(defun ns32k-find-insn (name &optional isa)
  "Find NS32000 instruction NAME in explicit ISA or across loaded NS32K model ISAs."
  (if isa
      (find-insn isa name)
      (let* ((ms (ns32k-models))
             (ordered (if (member :ns32532 ms) (cons :ns32532 (remove :ns32532 ms)) ms)))
        (loop for m in ordered
              for hit = (find name (isa-insn-list (ns32k-model-isa m)) :key #'insn-name)
              when hit return hit))))

(defun ns32k-insn-cost (insn &optional (model 'ns32k-532-gcc) isa)
  "-> the cost-entry of NS32000 instruction INSN (an insn-info or its name) under
   MODEL (default NS32K-532-GCC), and the kind it is priced as; nil without semantics"
  (let ((i (if (symbolp insn) (ns32k-find-insn insn isa) insn)))
    (when (and i (insn-body i))
      (cost-sem-entry i model))))

(defun ns32k-insn-cost-units (insn &optional (model 'ns32k-532-gcc) isa)
  "INSN's price as the matcher sums it (COST-UNITS); nil without semantics"
  (cost-units (ns32k-insn-cost insn model isa)))
