;;;; cost.lisp - Motorola 680x0 (68020/68040/68060) GCC-derived CPU cost models and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declarative cycle-cost models derived from GCC gcc/config/m68k/m68k.cc,
;;;; m68k.md and cf.md ([GCC16] *(unverified)*):
;;;;   - M68020-GCC: 68020/68030 CISC 3-stage pipeline + MC68881/68882 FPU
;;;;     coprocessor (2-cycle reg ALU, 28-cycle MUL, 78-cycle DIV, slow FP).
;;;;   - M68040-GCC (default for :m68k): 68040 6-stage pipelined single-issue
;;;;     CISC + on-chip IEEE FPU (1-cycle ALU, 16-cycle MUL, 44-cycle DIV,
;;;;     3-cycle FADD, 5-cycle FMUL, 38-cycle FDIV).
;;;;   - M68060-GCC: 68060 dual-issue superscalar (pOEP/sOEP) integer pipeline
;;;;     + branch cache + 2-cycle 32x32 hardware multiplier + pipelined FPU
;;;;     (64-bit MULL/DIVL trap as unimplemented integer, priced accordingly).
;;;; Registered via DEFARCHCOST so the build's *COST-CPU* is never modified.
;;;; M68K-INSN-COST and M68K-INSN-COST-UNITS keep their (m insn &optional model)
;;;; signature (used by src/isel/m68k.lisp), defaulting to the model matching M.

(in-package :isa.m68k)

(defarchcost m68020-gcc :isa :m68k :unit :cycle :default nil
  :doc "Motorola 68020/68030 + 68881/68882 FPU cost model derived from GCC m68k.cc/m68k.md ([GCC16] *(unverified)*)"
  :props (:source "gcc/config/m68k/m68k.cc, m68k.md"
          :issue-width 1
          :in-order t
          :pipeline-stages 3
          :ports ("ALU" "EA" "FPU"))
  :rows
  ((:alu (:x 2 2 1 "ALU" :gcc-rtx))
   (:shift (:x 4 4 1 "ALU" :gcc-rtx))
   (:mul (:x 28 28 1 "ALU" :gcc-rtx))
   (:mulh (:x 44 44 1 "ALU" :gcc-rtx))
   (:div32 (:x 78 78 1 "ALU" :gcc-rtx))
   (:div64 (:x 90 90 1 "ALU" :gcc-rtx))
   (:select (:x 4 4 2 "ALU" :gcc-est))
   (:setcc (:x 4 4 1 "ALU" :gcc-rtx))
   (:carry (:x 2 2 1 "ALU" :gcc-rtx))
   (:bitcnt (:x 12 12 1 "ALU" :gcc-rtx))
   (:bitmanip (:x 8 8 1 "ALU" :gcc-rtx))
   (:bitdeposit (:x 12 12 1 "ALU" :gcc-rtx))
   (:branch (:x 6 6 1 "ALU" :gcc-rtx))
   (:load (:x 4 4 1 "EA" :gcc-rtx))
   (:store (:x 4 4 1 "EA" :gcc-rtx))
   (:atomic (:x 14 14 1 "EA" :gcc-rtx))
   (:fence (:x 10 10 1 "EA" :gcc-est))
   (:pause (:x 4 4 1 "ALU" :gcc-est))
   (:timestamp (:x 12 12 1 "ALU" :gcc-est))
   (:crc (:x 24 20 8 "ALU" :gcc-est))
   (:libm (:x 120 110 24 "" :gcc-est))
   ;; MC68881/68882 FPU coprocessor latencies
   (:fadd (:x 51 48 1 "FPU" :gcc-rtx))
   (:fmul (:x 71 68 1 "FPU" :gcc-rtx))
   (:fma (:x 122 116 2 "FPU" :gcc-est))
   (:fdiv32 (:x 103 100 1 "FPU" :gcc-rtx))
   (:fdiv64 (:x 103 100 1 "FPU" :gcc-rtx))
   (:fsqrt32 (:x 107 104 1 "FPU" :gcc-rtx))
   (:fsqrt64 (:x 107 104 1 "FPU" :gcc-rtx))
   (:frcp (:x 103 100 1 "FPU" :gcc-est))
   (:fround (:x 55 52 1 "FPU" :gcc-rtx))
   (:fminmax (:x 56 52 2 "FPU" :gcc-est))
   (:fcmp (:x 33 30 1 "FPU" :gcc-rtx))
   (:fcvt (:x 36 34 1 "FPU" :gcc-rtx))
   (:cvt-i2f (:x 44 42 1 "FPU" :gcc-rtx))
   (:cvt-f2i (:x 52 50 1 "FPU" :gcc-rtx))
   (:mov-f2i (:x 24 22 1 "FPU" :gcc-rtx))
   (:mov-i2f (:x 24 22 1 "FPU" :gcc-rtx))))

(defarchcost m68040-gcc :isa :m68k :unit :cycle :default t
  :doc "Motorola 68040 6-stage pipelined CISC + on-chip FPU cost model derived from GCC m68k.cc/m68k.md ([GCC16] *(unverified)*)"
  :props (:source "gcc/config/m68k/m68k.cc, m68k.md"
          :issue-width 1
          :in-order t
          :pipeline-stages 6
          :ports ("IU" "EA" "FPU"))
  :rows
  ((:alu (:x 1 1 1 "IU" :gcc-rtx))
   (:shift (:x 2 2 1 "IU" :gcc-rtx))
   (:mul (:x 16 16 1 "IU" :gcc-rtx))
   (:mulh (:x 20 20 1 "IU" :gcc-rtx))
   (:div32 (:x 44 44 1 "IU" :gcc-rtx))
   (:div64 (:x 46 46 1 "IU" :gcc-rtx))
   (:select (:x 3 2 2 "IU" :gcc-est))
   (:setcc (:x 2 2 1 "IU" :gcc-rtx))
   (:carry (:x 1 1 1 "IU" :gcc-rtx))
   (:bitcnt (:x 7 7 1 "IU" :gcc-rtx))
   (:bitmanip (:x 5 5 1 "IU" :gcc-rtx))
   (:bitdeposit (:x 8 8 1 "IU" :gcc-rtx))
   (:branch (:x 2 2 1 "IU" :gcc-rtx))
   (:load (:x 2 1 1 "EA" :gcc-rtx))
   (:store (:x 1 1 1 "EA" :gcc-rtx))
   (:atomic (:x 10 10 1 "EA" :gcc-rtx))
   (:fence (:x 8 8 1 "EA" :gcc-est))
   (:pause (:x 3 3 1 "IU" :gcc-est))
   (:timestamp (:x 8 8 1 "IU" :gcc-est))
   (:crc (:x 16 14 6 "IU" :gcc-est))
   (:libm (:x 64 56 24 "" :gcc-est))
   ;; On-chip 68040 IEEE FPU
   (:fadd (:x 3 3 1 "FPU" :gcc-rtx))
   (:fmul (:x 5 5 1 "FPU" :gcc-rtx))
   (:fma (:x 8 8 2 "FPU" :gcc-est))
   (:fdiv32 (:x 38 38 1 "FPU" :gcc-rtx))
   (:fdiv64 (:x 38 38 1 "FPU" :gcc-rtx))
   (:fsqrt32 (:x 103 103 1 "FPU" :gcc-rtx))
   (:fsqrt64 (:x 103 103 1 "FPU" :gcc-rtx))
   (:frcp (:x 38 38 1 "FPU" :gcc-est))
   (:fround (:x 4 4 1 "FPU" :gcc-rtx))
   (:fminmax (:x 6 6 2 "FPU" :gcc-est))
   (:fcmp (:x 3 3 1 "FPU" :gcc-rtx))
   (:fcvt (:x 3 3 1 "FPU" :gcc-rtx))
   (:cvt-i2f (:x 4 4 1 "FPU" :gcc-rtx))
   (:cvt-f2i (:x 4 4 1 "FPU" :gcc-rtx))
   (:mov-f2i (:x 3 3 1 "FPU" :gcc-rtx))
   (:mov-i2f (:x 3 3 1 "FPU" :gcc-rtx))))

(defarchcost m68060-gcc :isa :m68k :unit :cycle :default nil
  :doc "Motorola 68060 dual-issue superscalar (pOEP/sOEP) + pipelined FPU cost model derived from GCC m68k.cc/m68k.md ([GCC16] *(unverified)*)"
  :props (:source "gcc/config/m68k/m68k.cc, m68k.md"
          :issue-width 2
          :in-order t
          :pipeline-stages 10
          :ports ("pOEP" "sOEP" "FPU"))
  :rows
  ((:alu (:x 1 0.5 1 "pOEP sOEP" :gcc-rtx))
   (:shift (:x 1 0.5 1 "pOEP sOEP" :gcc-rtx))
   (:mul (:x 2 2 1 "pOEP" :gcc-rtx))
   ;; 64-bit MULL/DIVL trap as unimplemented integer on 68060 (handled in software)
   (:mulh (:x 36 36 20 "pOEP" :gcc-rtx))
   (:div32 (:x 22 22 1 "pOEP" :gcc-rtx))
   (:div64 (:x 48 48 24 "pOEP" :gcc-rtx))
   (:select (:x 2 1 2 "pOEP sOEP" :gcc-est))
   (:setcc (:x 1 1 1 "pOEP" :gcc-rtx))
   (:carry (:x 1 1 1 "pOEP" :gcc-rtx))
   (:bitcnt (:x 6 6 1 "pOEP" :gcc-rtx))
   (:bitmanip (:x 4 4 1 "pOEP" :gcc-rtx))
   (:bitdeposit (:x 6 6 1 "pOEP" :gcc-rtx))
   (:branch (:x 1 1 1 "pOEP" :gcc-rtx))
   (:load (:x 1 0.5 1 "pOEP sOEP" :gcc-rtx))
   (:store (:x 1 1 1 "pOEP" :gcc-rtx))
   (:atomic (:x 10 10 1 "pOEP" :gcc-rtx))
   (:fence (:x 6 6 1 "pOEP" :gcc-est))
   (:pause (:x 2 2 1 "pOEP" :gcc-est))
   (:timestamp (:x 6 6 1 "pOEP" :gcc-est))
   (:crc (:x 12 10 6 "pOEP" :gcc-est))
   (:libm (:x 48 40 24 "" :gcc-est))
   ;; Pipelined 68060 IEEE FPU
   (:fadd (:x 3 1 1 "FPU" :gcc-rtx))
   (:fmul (:x 3 1 1 "FPU" :gcc-rtx))
   (:fma (:x 6 2 2 "FPU" :gcc-est))
   (:fdiv32 (:x 37 37 1 "FPU" :gcc-rtx))
   (:fdiv64 (:x 37 37 1 "FPU" :gcc-rtx))
   (:fsqrt32 (:x 68 68 1 "FPU" :gcc-rtx))
   (:fsqrt64 (:x 68 68 1 "FPU" :gcc-rtx))
   (:frcp (:x 37 37 1 "FPU" :gcc-est))
   (:fround (:x 3 1 1 "FPU" :gcc-rtx))
   (:fminmax (:x 4 2 2 "FPU" :gcc-est))
   (:fcmp (:x 1 1 1 "FPU" :gcc-rtx))
   (:fcvt (:x 3 1 1 "FPU" :gcc-rtx))
   (:cvt-i2f (:x 3 1 1 "FPU" :gcc-rtx))
   (:cvt-f2i (:x 3 1 1 "FPU" :gcc-rtx))
   (:mov-f2i (:x 2 1 1 "FPU" :gcc-rtx))
   (:mov-i2f (:x 2 1 1 "FPU" :gcc-rtx))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun m68k-cost-model-for (m)
    "Select the registered GCC-derived 680x0 cost model matching CPU model M."
    (let ((k (if (symbolp m) (intern (symbol-name m) :keyword) m)))
      (case k
        ((:m68060 :m68ec060 :m68lc060) 'm68060-gcc)
        ((:m68040 :m68ec040 :m68lc040) 'm68040-gcc)
        (otherwise 'm68020-gcc))))

  (defun m68k-insn-cost (m insn &optional model)
    "-> the cost entry of instruction INSN (an insn-info or its name) of model
     M (a keyword) under MODEL (defaults to the GCC-derived 680x0 cost model
     matching M), and the kind it is priced as; nil when INSN has no semantics in M"
    (let ((i (if (symbolp insn)
                 (find insn (isa-insn-list (m68k-model-isa m)) :key #'insn-name)
                 insn))
          (cm (or model (m68k-cost-model-for m))))
      ;; the model's ISA in scope: its body's MCALLs expand to its functions
      (when (and i (insn-body i))
        (let ((core::*isa-context* (insn-isa i)))
          (cost-sem-entry (insn-body i) cm (insn-isa i) i)))))

  (defun m68k-insn-cost-units (m insn &optional model)
    "INSN's price in model M as the matcher sums it (COST-UNITS); nil without semantics"
    (let ((e (m68k-insn-cost m insn model)))
      (and e (cost-units e)))))
