;;;; cost.lisp - AMD Am29000/Am29050 instruction cost pricing and GCC-derived Am29050 RISC cost model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Registers the declarative historical GCC-derived Am29000 cost model
;;;; AMD29K-29050-GCC via DEFARCHCOST (without clobbering *COST-CPU*),
;;;; modelling the AMD Am29050 (4-stage pipelined Harvard-bus RISC with
;;;; 128-entry local register stack cache, branch target cache, delayed
;;;; branches and on-chip pipelined IEEE 754 FPU/FMAC) from historical GCC 3.0
;;;; gcc/config/a29k/a29k.c, a29k.h and a29k.md *(unverified)*.

(in-package :isa.amd29k)

(defarchcost amd29k-29050-gcc :isa :amd29k :unit :cycle
  :doc "AMD Am29050 (4-stage pipelined RISC with on-chip FPU/FMAC and BTC) derived from historical GCC 3.0 gcc/config/a29k/ *(unverified)*"
  :props (:source :gcc :gcc-backend "a29k" :gcc-tune "29050" :gcc-version "3.0"
          :issue-width 1 :in-order t :load-use-latency 3 :mispredict 3
          :l1i-line 16 :l1d-line 16 :gpr-regs 192 :vector-regs 0
          :features ("am29050" "fmac" "btc"))
  :rows
  ((:alu        (:x 1   1.0  1 "ALU"   :gcc))
   (:shift      (:x 1   1.0  1 "ALU"   :gcc))
   (:mul        (:x 3   3.0  1 "FMUL"  :gcc))
   (:mulh       (:x 4   4.0  1 "FMUL"  :gcc))
   (:div32      (:x 34  34.0 4 "ALU"   :gcc))
   (:div64      (:x 68  68.0 8 "ALU"   :gcc))
   (:select     (:x 2   2.0  2 "ALU"   :gcc))
   (:setcc      (:x 1   1.0  1 "ALU"   :gcc))
   (:carry      (:x 1   1.0  1 "ALU"   :gcc))
   (:bitcnt     (:x 1   1.0  1 "ALU"   :gcc))
   (:bitmanip   (:x 1   1.0  1 "ALU"   :gcc))
   (:bitdeposit (:x 1   1.0  1 "ALU"   :gcc))
   (:branch     (:x 1   1.0  1 "BR"    :gcc))
   (:load       (:x 3   1.0  1 "LSU"   :gcc))
   (:store      (:x 1   1.0  1 "LSU"   :gcc))
   (:atomic     (:x 10  10.0 1 "LSU"   :gcc))
   (:fence      (:x 6   6.0  1 "SYS"   :gcc))
   (:pause      (:x 4   4.0  1 "SYS"   :gcc))
   (:timestamp  (:x 4   4.0  1 "SYS"   :gcc))
   (:crc        (:x 8   8.0  4 "ALU"   :gcc))
   (:libm       (:x 28  22.0 16 "FPU"  :gcc))
   (:fadd       (:x 3   1.0  1 "FALU"  :gcc))
   (:fmul       (:x 3   1.0  1 "FMUL"  :gcc))
   (:fma        (:x 3   1.0  1 "FMAC"  :gcc))
   (:fdiv32     (:x 11  10.0 1 "FDIV"  :gcc))
   (:fdiv64     (:x 18  17.0 1 "FDIV"  :gcc))
   (:fsqrt32    (:x 22  21.0 1 "FDIV"  :gcc))
   (:fsqrt64    (:x 36  35.0 1 "FDIV"  :gcc))
   (:frcp       (:x 11  10.0 1 "FDIV"  :gcc))
   (:fround     (:x 3   1.0  1 "FALU"  :gcc))
   (:fminmax    (:x 3   1.0  1 "FALU"  :gcc))
   (:fcmp       (:x 3   1.0  1 "FALU"  :gcc))
   (:fcvt       (:x 3   1.0  1 "FALU"  :gcc))
   (:cvt-i2f    (:x 3   1.0  1 "FALU"  :gcc))
   (:cvt-f2i    (:x 3   1.0  1 "FALU"  :gcc))
   (:mov-f2i    (:x 1   1.0  1 "ALU"   :gcc))
   (:mov-i2f    (:x 1   1.0  1 "ALU"   :gcc))))

(defun amd29k-find-insn (name &optional isa)
  "Find Am29000 instruction NAME in explicit ISA or across loaded AMD29K model ISAs."
  (if isa
      (find-insn isa name)
      (let* ((ms (amd29k-models))
             (ordered (if (member :am29050 ms) (cons :am29050 (remove :am29050 ms)) ms)))
        (loop for m in ordered
              for hit = (find name (isa-insn-list (amd29k-model-isa m)) :key #'insn-name)
              when hit return hit))))

(defun amd29k-insn-cost (insn &optional (model 'amd29k-29050-gcc) isa)
  "-> the cost-entry of Am29000 instruction INSN (an insn-info or its name) under
   MODEL (default AMD29K-29050-GCC), and the kind it is priced as; nil without semantics"
  (let ((i (if (symbolp insn) (amd29k-find-insn insn isa) insn)))
    (when (and i (insn-body i))
      (cost-sem-entry i model))))

(defun amd29k-insn-cost-units (insn &optional (model 'amd29k-29050-gcc) isa)
  "INSN's price as the matcher sums it (COST-UNITS); nil without semantics"
  (cost-units (amd29k-insn-cost insn model isa)))
