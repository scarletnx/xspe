;;;; cost.lisp - AVR GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declarative cycle cost model for the 8-bit Harvard AVR architecture
;;;; (AVRe/AVR5/XMEGA core, e.g. ATmega328P), derived from GCC's machine
;;;; description gcc/config/avr/avr.cc (avr_rtx_costs_1) and avr.md [GCC16]
;;;; *(unverified: recalled from GCC avr backend tables)*.
;;;;
;;;; Key timings: 1-cycle 8-bit ALU/carry/bit ops, 2-cycle SRAM LDS/STS/LD/ST,
;;;; 2-cycle 8x8->16 hardware MUL/MULS/FMUL, 1/2/3-cycle branches (2-cycle
;;;; taken), and expensive multi-byte libgcc software division and soft-float.
;;;; Uses DEFARCHCOST so *COST-CPU* is never overwritten.

(in-package :isa.avr)

(defarchcost avr-gcc :isa :avr :unit :cycle
  :doc "Atmel/Microchip 8-bit Harvard AVR (AVRe/AVR5) GCC cost model [GCC16] *(unverified)*"
  :props (:gcc-backend "avr"
          :word-bits 8
          :gpr-regs 32
          :vector-regs 0
          :dispatch 1
          :issue-width 1
          :pipeline :in-order-2stage
          :load-use-latency 2
          :taken-branch-penalty 1
          :mispredict 1
          :has-hw-mul t
          :has-hw-div nil
          :has-fpu nil
          :soft-float t
          :ports ("ALU" "MUL" "LSU" "BR"))
  :rows
  ((:alu        (:x 1    1    1   "ALU" :gcc))
   (:shift      (:x 1    1    1   "ALU" :gcc))
   (:mul        (:x 2    2    1   "MUL" :gcc))
   (:mulh       (:x 2    2    1   "MUL" :gcc))
   (:div32      (:x 600  600  40  ""    :libgcc))
   (:div64      (:x 1800 1800 80  ""    :libgcc))
   (:select     (:x 3    3    3   "ALU" :gcc))
   (:setcc      (:x 2    2    2   "ALU" :gcc))
   (:carry      (:x 1    1    1   "ALU" :gcc))
   (:bitcnt     (:x 16   16   12  ""    :libgcc))
   (:bitmanip   (:x 1    1    1   "ALU" :gcc))
   (:bitdeposit (:x 24   24   18  ""    :libgcc))
   (:branch     (:x 2    2    1   "BR"  :gcc))
   (:load       (:x 2    2    1   "LSU" :gcc))
   (:store      (:x 2    2    1   "LSU" :gcc))
   (:atomic     (:x 2    2    1   "LSU" :gcc))
   (:fence      (:x 1    1    1   "ALU" :gcc))
   (:pause      (:x 1    1    1   "ALU" :gcc))
   (:timestamp  (:x 2    2    1   "LSU" :gcc))
   (:crc        (:x 20   20   14  ""    :libgcc))
   (:libm       (:x 1200 1200 120 ""    :libgcc))
   (:fadd       (:x 120  120  40  ""    :libgcc))
   (:fmul       (:x 140  140  45  ""    :libgcc))
   (:fma        (:x 260  260  85  ""    :libgcc))
   (:fdiv32     (:x 420  420  90  ""    :libgcc))
   (:fdiv64     (:x 1400 1400 160 ""    :libgcc))
   (:fsqrt32    (:x 450  450  95  ""    :libgcc))
   (:fsqrt64    (:x 1500 1500 170 ""    :libgcc))
   (:frcp       (:x 420  420  90  ""    :libgcc))
   (:fround     (:x 80   80   30  ""    :libgcc))
   (:fminmax    (:x 50   50   20  ""    :libgcc))
   (:fcmp       (:x 40   40   18  ""    :libgcc))
   (:fcvt       (:x 140  140  45  ""    :libgcc))
   (:cvt-i2f    (:x 110  110  35  ""    :libgcc))
   (:cvt-f2i    (:x 110  110  35  ""    :libgcc))
   (:mov-f2i    (:x 4    4    4   "ALU" :gcc))
   (:mov-i2f    (:x 4    4    4   "ALU" :gcc))))

(defun avr-insn-cost (insn &optional (model 'avr-gcc))
  "-> the cost-entry of AVR instruction INSN (an insn-info or its name) under
   MODEL (default AVR-GCC; GENERIC-CPU also supported), and the kind it is
   priced as; nil when INSN has no semantics."
  (let ((i (if (symbolp insn) (find-insn 'avr insn) insn)))
    (when (and i (insn-body i))
      (let ((*isa-context* (insn-isa i)))
        (cost-sem-entry (insn-body i) model (insn-isa i) i)))))

(defun avr-insn-cost-units (insn &optional (model 'avr-gcc))
  "INSN's price as the matcher sums it (COST-UNITS); nil without semantics."
  (cost-units (avr-insn-cost insn model)))
