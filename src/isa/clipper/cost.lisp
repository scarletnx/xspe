;;;; cost.lisp - Intergraph CLIPPER instruction cost pricing and GCC-derived C300 RISC cost model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Registers the declarative historical GCC-derived CLIPPER cost model
;;;; CLIPPER-C300-GCC via DEFARCHCOST (without clobbering *COST-CPU*),
;;;; modelling the Fairchild/Intergraph CLIPPER C300 (3-stage pipelined RISC
;;;; with dual 4 KiB CAMMUs and on-chip IEEE 754 FPU) from historical GCC 3.0
;;;; gcc/config/clipper/clipper.c, clipper.h and clipper.md *(unverified)*.

(in-package :isa.clipper)

(defarchcost clipper-c300-gcc :isa :clipper :unit :cycle
  :doc "Intergraph CLIPPER C300 (3-stage pipelined RISC with dual CAMMUs and on-chip FPU) derived from historical GCC 3.0 gcc/config/clipper/ *(unverified)*"
  :props (:source :gcc :gcc-backend "clipper" :gcc-tune "c300" :gcc-version "3.0"
          :issue-width 1 :in-order t :load-use-latency 3 :mispredict 4
          :l1i-line 16 :l1d-line 16 :gpr-regs 16 :vector-regs 0
          :features ("c300" "fpu"))
  :rows
  ((:alu        (:x 1   1.0  1 "ALU"   :gcc))
   (:shift      (:x 1   1.0  1 "SHF"   :gcc))
   (:mul        (:x 8   7.0  1 "ALU"   :gcc))
   (:mulh       (:x 10  9.0  1 "ALU"   :gcc))
   (:div32      (:x 34  34.0 1 "ALU"   :gcc))
   (:div64      (:x 68  68.0 2 "ALU"   :gcc))
   (:select     (:x 2   2.0  2 "ALU"   :gcc))
   (:setcc      (:x 1   1.0  1 "ALU"   :gcc))
   (:carry      (:x 1   1.0  1 "ALU"   :gcc))
   (:bitcnt     (:x 6   6.0  4 "ALU"   :gcc))
   (:bitmanip   (:x 2   2.0  2 "SHF"   :gcc))
   (:bitdeposit (:x 3   3.0  2 "SHF"   :gcc))
   (:branch     (:x 2   2.0  1 "BR"    :gcc))
   (:load       (:x 3   2.0  1 "CAMMU" :gcc))
   (:store      (:x 2   2.0  1 "CAMMU" :gcc))
   (:atomic     (:x 12  12.0 1 "CAMMU" :gcc))
   (:fence      (:x 8   8.0  1 "SYS"   :gcc))
   (:pause      (:x 4   4.0  1 "SYS"   :gcc))
   (:timestamp  (:x 8   8.0  1 "SYS"   :gcc))
   (:crc        (:x 10  10.0 4 "ALU"   :gcc))
   (:libm       (:x 36  30.0 16 "FPU"  :gcc))
   (:fadd       (:x 4   3.0  1 "FPU"   :gcc))
   (:fmul       (:x 6   5.0  1 "FPU"   :gcc))
   (:fma        (:x 10  8.0  2 "FPU"   :gcc))
   (:fdiv32     (:x 20  18.0 1 "FPU"   :gcc))
   (:fdiv64     (:x 34  32.0 1 "FPU"   :gcc))
   (:fsqrt32    (:x 28  26.0 2 "FPU"   :gcc))
   (:fsqrt64    (:x 44  42.0 2 "FPU"   :gcc))
   (:frcp       (:x 20  18.0 1 "FPU"   :gcc))
   (:fround     (:x 5   4.0  1 "FPU"   :gcc))
   (:fminmax    (:x 4   3.0  1 "FPU"   :gcc))
   (:fcmp       (:x 3   2.0  1 "FPU"   :gcc))
   (:fcvt       (:x 5   4.0  1 "FPU"   :gcc))
   (:cvt-i2f    (:x 6   5.0  1 "FPU"   :gcc))
   (:cvt-f2i    (:x 6   5.0  1 "FPU"   :gcc))
   (:mov-f2i    (:x 4   3.0  1 "FPU"   :gcc))
   (:mov-i2f    (:x 4   3.0  1 "FPU"   :gcc))))

(defun clipper-insn-cost (insn &optional (model 'clipper-c300-gcc))
  "-> the cost-entry of CLIPPER instruction INSN (an insn-info or its name) under
   MODEL (default CLIPPER-C300-GCC), and the kind it is priced as; nil without semantics"
  (let ((i (if (symbolp insn) (find-insn 'clipper insn) insn)))
    (when (and i (insn-body i))
      (cost-sem-entry i model))))

(defun clipper-insn-cost-units (insn &optional (model 'clipper-c300-gcc))
  "INSN's price as the matcher sums it (COST-UNITS); nil without semantics"
  (cost-units (clipper-insn-cost insn model)))
