;;;; cost.lisp - TI TMS320C6000 (C6x / C674x) GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declarative cycle-cost model derived from GCC gcc/config/c6x/c6x.cc,
;;;; c6x.md, c64x.md and c674x.md ([GCC16] *(unverified)*): TI C674x 8-way
;;;; VLIW DSP (dual A/B clusters, .L/.S/.M/.D units per side, 4 load delay
;;;; slots / 5-cycle load latency, 1-cycle ALU, 2-cycle 16x16 MPY, 5 branch
;;;; delay slots / 6-cycle branch latency, C64x+ packed SIMD and C674x FP).
;;;; Registered via DEFARCHCOST so the build's *COST-CPU* is never modified.

(in-package :isa.c6x)

(defarchcost c674x-gcc :isa :c6x :unit :cycle
  :doc "TI TMS320C674x 8-way VLIW DSP cost model derived from GCC c6x.cc/c6x.md/c64x.md/c674x.md ([GCC16] *(unverified)*)"
  :props (:source "gcc/config/c6x/c6x.cc, c6x.md, c64x.md, c674x.md"
          :issue-width 8
          :in-order t
          :vliw t
          :clusters 2
          :load-delay-slots 4
          :branch-delay-slots 5
          :ports (".L1" ".L2" ".S1" ".S2" ".M1" ".M2" ".D1" ".D2"))
  :rows
  ((:alu (:x 1 0.25 1 ".L1 .L2 .S1 .S2" :gcc-md))
   (:shift (:x 1 0.5 1 ".S1 .S2" :gcc-md))
   (:mul (:x 2 0.5 1 ".M1 .M2" :gcc-md))
   (:mulh (:x 4 0.5 1 ".M1 .M2" :gcc-md))
   (:div32 (:x 36 36 32 ".L1 .L2 .S1 .S2" :gcc-rtx))
   (:div64 (:x 72 72 64 ".L1 .L2 .S1 .S2" :gcc-rtx))
   (:select (:x 1 0.25 1 ".L1 .L2 .S1 .S2" :gcc-md))
   (:setcc (:x 1 0.5 1 ".L1 .L2" :gcc-md))
   (:carry (:x 1 0.5 1 ".L1 .L2" :gcc-md))
   (:bitcnt (:x 1 0.5 1 ".L1 .L2" :gcc-md))
   (:bitmanip (:x 1 0.5 1 ".S1 .S2" :gcc-md))
   (:bitdeposit (:x 2 0.5 1 ".M1 .M2" :gcc-md))
   (:branch (:x 6 1 1 ".S1 .S2" :gcc-md))
   (:load (:x 5 0.5 1 ".D1 .D2" :gcc-md))
   (:store (:x 1 0.5 1 ".D1 .D2" :gcc-md))
   (:atomic (:x 6 4 2 ".D1 .D2" :gcc-est))
   (:fence (:x 8 8 1 ".D1 .D2" :gcc-est))
   (:pause (:x 1 1 1 ".S1 .S2" :gcc-est))
   (:timestamp (:x 1 1 1 ".S2" :gcc-est))
   (:crc (:x 8 4 4 ".M1 .M2" :gcc-est))
   (:libm (:x 40 32 24 "" :gcc-est))
   (:fadd (:x 4 0.5 1 ".L1 .L2" :gcc-md))
   (:fmul (:x 4 0.5 1 ".M1 .M2" :gcc-md))
   (:fma (:x 8 1 2 ".M1 .M2 .L1 .L2" :gcc-md))
   (:fdiv32 (:x 16 8 8 ".S1 .S2 .M1 .M2 .L1 .L2" :gcc-rtx))
   (:fdiv64 (:x 32 18 14 ".S1 .S2 .M1 .M2 .L1 .L2" :gcc-rtx))
   (:fsqrt32 (:x 18 10 9 ".S1 .S2 .M1 .M2 .L1 .L2" :gcc-rtx))
   (:fsqrt64 (:x 36 20 16 ".S1 .S2 .M1 .M2 .L1 .L2" :gcc-rtx))
   (:frcp (:x 2 0.5 1 ".S1 .S2" :gcc-md))
   (:fround (:x 4 0.5 1 ".L1 .L2" :gcc-md))
   (:fminmax (:x 2 0.5 1 ".S1 .S2" :gcc-md))
   (:fcmp (:x 1 0.5 1 ".S1 .S2" :gcc-md))
   (:fcvt (:x 4 0.5 1 ".L1 .L2" :gcc-md))
   (:cvt-i2f (:x 4 0.5 1 ".L1 .L2" :gcc-md))
   (:cvt-f2i (:x 4 0.5 1 ".L1 .L2" :gcc-md))
   (:mov-f2i (:x 1 0.25 1 ".L1 .L2 .S1 .S2" :gcc-md))
   (:mov-i2f (:x 1 0.25 1 ".L1 .L2 .S1 .S2" :gcc-md))
   ;; C64x+ packed SIMD (2x16 / 4x8 in 32-bit registers)
   (:valu (:x 1 0.25 1 ".L1 .L2 .S1 .S2" :gcc-md))
   (:vcmp (:x 1 0.5 1 ".S1 .S2" :gcc-md))
   (:vshift (:x 1 0.5 1 ".S1 .S2" :gcc-md))
   (:vmul (:x 2 0.5 1 ".M1 .M2" :gcc-md))
   (:vmul32 (:x 4 0.5 1 ".M1 .M2" :gcc-md))
   (:vmul64 (:x 4 1 2 ".M1 .M2" :gcc-est))
   (:vshuf (:x 1 0.5 1 ".L1 .L2 .S1 .S2" :gcc-md))
   (:vperm (:x 2 0.5 1 ".M1 .M2" :gcc-md))
   (:vblend (:x 1 0.5 1 ".L1 .L2 .S1 .S2" :gcc-md))
   (:vselect (:x 1 0.5 1 ".L1 .L2 .S1 .S2" :gcc-md))
   (:vextract (:x 1 0.5 1 ".S1 .S2" :gcc-md))
   (:vinsert (:x 1 0.5 1 ".S1 .S2" :gcc-md))
   (:vmovmsk (:x 1 0.5 1 ".S1 .S2" :gcc-md))
   (:vtest (:x 1 0.5 1 ".S1 .S2" :gcc-md))
   (:vwiden (:x 1 0.5 1 ".L1 .L2 .S1 .S2" :gcc-md))
   (:vhadd (:x 4 0.5 1 ".M1 .M2" :gcc-md))
   (:vsad (:x 4 0.5 1 ".M1 .M2" :gcc-md))
   (:vcvt (:x 4 0.5 1 ".L1 .L2" :gcc-md))
   (:vbitcnt (:x 2 0.5 1 ".M1 .M2" :gcc-md))
   (:vload (:x 5 0.5 1 ".D1 .D2" :gcc-md))
   (:vstore (:x 1 0.5 1 ".D1 .D2" :gcc-md))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun c6x-find-insn (insn &optional isa)
    "Resolve INSN (an insn-info or symbol) in ISA or across loaded C6x models."
    (cond ((insn-info-p insn) insn)
          (isa (find-insn (if (keywordp isa) (c6x-model-isa isa) isa) insn))
          (t (loop for m in (reverse (c6x-models))
                   for i = (find insn (isa-insn-list (c6x-model-isa m)) :key #'insn-name)
                   when i return i))))

  (defun c6x-insn-cost (insn &optional (model 'c674x-gcc) isa)
    "-> the cost entry of TI C6x instruction INSN under MODEL (default C674X-GCC)."
    (let ((i (c6x-find-insn insn isa)))
      (when (and i (insn-body i))
        (let ((core::*isa-context* (insn-isa i)))
          (cost-sem-entry (insn-body i) model (insn-isa i) i)))))

  (defun c6x-insn-cost-units (insn &optional (model 'c674x-gcc) isa)
    "-> the matcher cost units of TI C6x instruction INSN under MODEL."
    (let ((e (c6x-insn-cost insn model isa)))
      (and e (cost-units e)))))
