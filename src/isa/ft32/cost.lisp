;;;; cost.lisp - FTDI FT32 GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declarative cycle cost model for the FTDI FT32 32-bit Harvard RISC MCU
;;;; (FT90x/FT93x), derived from GCC's machine description
;;;; gcc/config/ft32/ft32.cc (ft32_rtx_costs) and ft32.md [GCC16]
;;;; *(unverified: recalled from GCC ft32 backend tables)*.
;;;;
;;;; Key timings: 1-cycle 32-bit ALU/shift/bitfield (BINS/BEXTU/BEXTS/FLIP),
;;;; 2-cycle load/store/branch, hardware FFU 32-bit multiply (~3 cycles) and
;;;; divide (~34 cycles), and libgcc soft-float.
;;;; Uses DEFARCHCOST so *COST-CPU* is never overwritten.

(in-package :isa.ft32)

(defarchcost ft32-gcc :isa :ft32 :unit :cycle
  :doc "FTDI FT32 32-bit Harvard RISC MCU GCC cost model [GCC16] *(unverified)*"
  :props (:gcc-backend "ft32"
          :word-bits 32
          :gpr-regs 32
          :vector-regs 0
          :dispatch 1
          :issue-width 1
          :pipeline :in-order
          :load-use-latency 2
          :taken-branch-penalty 1
          :mispredict 1
          :has-hw-mul t
          :has-hw-div t
          :has-fpu nil
          :soft-float t
          :ports ("ALU" "FFU" "LSU" "BR"))
  :rows
  ((:alu        (:x 1   1   1   "ALU" :gcc))
   (:shift      (:x 1   1   1   "ALU" :gcc))
   (:mul        (:x 3   3   1   "FFU" :gcc))
   (:mulh       (:x 4   4   1   "FFU" :gcc))
   (:div32      (:x 34  34  1   "FFU" :gcc))
   (:div64      (:x 160 160 45  ""    :libgcc))
   (:select     (:x 3   3   2   "ALU" :gcc))
   (:setcc      (:x 2   2   2   "ALU" :gcc))
   (:carry      (:x 2   2   2   "ALU" :gcc))
   (:bitcnt     (:x 16  16  10  ""    :libgcc))
   (:bitmanip   (:x 1   1   1   "ALU" :gcc))
   (:bitdeposit (:x 1   1   1   "ALU" :gcc))
   (:branch     (:x 2   2   1   "BR"  :gcc))
   (:load       (:x 2   2   1   "LSU" :gcc))
   (:store      (:x 2   2   1   "LSU" :gcc))
   (:atomic     (:x 3   3   1   "LSU" :gcc))
   (:fence      (:x 1   1   1   "ALU" :gcc))
   (:pause      (:x 1   1   1   "ALU" :gcc))
   (:timestamp  (:x 2   2   1   "LSU" :gcc))
   (:crc        (:x 16  16  12  ""    :libgcc))
   (:libm       (:x 320 320 95  ""    :libgcc))
   (:fadd       (:x 36  36  25  ""    :libgcc))
   (:fmul       (:x 28  28  18  ""    :libgcc))
   (:fma        (:x 64  64  43  ""    :libgcc))
   (:fdiv32     (:x 75  75  40  ""    :libgcc))
   (:fdiv64     (:x 240 240 110 ""    :libgcc))
   (:fsqrt32    (:x 95  95  55  ""    :libgcc))
   (:fsqrt64    (:x 260 260 120 ""    :libgcc))
   (:frcp       (:x 75  75  40  ""    :libgcc))
   (:fround     (:x 28  28  20  ""    :libgcc))
   (:fminmax    (:x 14  14  10  ""    :libgcc))
   (:fcmp       (:x 16  16  12  ""    :libgcc))
   (:fcvt       (:x 34  34  24  ""    :libgcc))
   (:cvt-i2f    (:x 30  30  20  ""    :libgcc))
   (:cvt-f2i    (:x 30  30  20  ""    :libgcc))
   (:mov-f2i    (:x 1   1   1   "ALU" :gcc))
   (:mov-i2f    (:x 1   1   1   "ALU" :gcc))))

(defun ft32-insn-cost (insn &optional (model 'ft32-gcc))
  "Return the core cost-entry of FT32 instruction INSN under MODEL
   (default FT32-GCC; GENERIC-CPU also supported)."
  (let ((i (if (symbolp insn) (find-insn 'ft32 insn) insn)))
    (when (and i (insn-body i))
      (let ((*isa-context* (insn-isa i)))
        (cost-sem-entry (insn-body i) model 'ft32 i)))))

(defun ft32-insn-cost-units (insn &optional (model 'ft32-gcc))
  "Return integer cost units for FT32 instruction INSN under MODEL."
  (let ((base (or (let ((e (ft32-insn-cost insn model)))
                    (and e (cost-units e)))
                  1000)))
    (+ base 500)))
