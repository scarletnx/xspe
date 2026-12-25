;;;; cost.lisp - SuperH per-model cycle facts and GCC-derived SH-4 superscalar CPU cost model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Keeps two complementary layers:
;;;; 1. SH-INSN-CYCLES / SH-INSN-COST-UNITS: per-model exact cycle counts from
;;;;    the timing model of [MAME] (commit 9827254c): every instruction takes
;;;;    one cycle and the table below records the extra cycles (and :taken
;;;;    branch penalties) across SH-1..SH-4. Used directly by src/isel/sh.lisp
;;;;    and tests/isa/sh/enc.lisp.
;;;; 2. SH4-GCC (DEFARCHCOST): declarative dual-issue in-order SuperH-4
;;;;    (SH7750) pipeline cost model derived from GCC gcc/config/sh/sh.cc and
;;;;    sh4.md ([GCC16] *(unverified)*) covering issue groups (EX/MT/LS/BR/FE/CO),
;;;;    single-precision FMAC (3 cyc), FDIV (12 SP / 25 DP), and FSQRT
;;;;    (11 SP / 24 DP), registered without modifying *COST-CPU*.

(in-package :isa.sh)

(defarchcost sh4-gcc :isa :sh :unit :cycle
  :doc "Hitachi/Renesas SuperH-4 (SH7750) dual-issue in-order pipeline cost model derived from GCC sh.cc/sh4.md ([GCC16] *(unverified)*)"
  :props (:source "gcc/config/sh/sh.cc, sh4.md"
          :issue-width 2
          :in-order t
          :pipeline-stages 5
          :fpu-pipeline-stages 7
          :branch-delay-slots 1
          :ports ("EX" "MT" "LS" "BR" "FE" "F1" "F2" "F3" "CO"))
  :rows
  ((:alu (:x 1 0.5 1 "EX MT" :gcc-md))
   (:shift (:x 1 1 1 "EX" :gcc-md))
   (:mul (:x 4 2 1 "CO F1" :gcc-md))
   (:mulh (:x 4 2 1 "CO F1" :gcc-md))
   (:div32 (:x 36 36 34 "EX" :gcc-rtx))
   (:div64 (:x 72 72 68 "EX" :gcc-rtx))
   (:select (:x 2 1 1 "EX MT" :gcc-est))
   (:setcc (:x 1 1 1 "EX MT" :gcc-md))
   (:carry (:x 1 1 1 "EX" :gcc-md))
   (:bitcnt (:x 6 4 4 "EX" :gcc-est))
   (:bitmanip (:x 1 1 1 "EX" :gcc-md))
   (:bitdeposit (:x 2 2 2 "EX" :gcc-est))
   (:branch (:x 2 1 1 "BR" :gcc-md))
   (:load (:x 2 1 1 "LS" :gcc-md))
   (:store (:x 1 1 1 "LS" :gcc-md))
   (:atomic (:x 4 4 1 "CO LS" :gcc-md))
   (:fence (:x 6 6 1 "CO" :gcc-est))
   (:pause (:x 3 3 1 "CO" :gcc-md))
   (:timestamp (:x 4 2 1 "CO" :gcc-est))
   (:crc (:x 8 6 4 "EX" :gcc-est))
   (:libm (:x 36 28 24 "" :gcc-est))
   ;; SH-4 FPU (sh4.md: FADD/FMUL/FMAC 3 cyc SP; FDIV 12 SP / 25 DP; FSQRT 11 SP / 24 DP)
   (:fadd (:x 3 1 1 "FE F1" :gcc-md))
   (:fmul (:x 3 1 1 "FE F1" :gcc-md))
   (:fma (:x 3 1 1 "FE F1" :gcc-md))
   (:fdiv32 (:x 12 10 1 "FE F3" :gcc-md))
   (:fdiv64 (:x 25 23 1 "FE F3" :gcc-md))
   (:fsqrt32 (:x 11 9 1 "FE F3" :gcc-md))
   (:fsqrt64 (:x 24 22 1 "FE F3" :gcc-md))
   (:frcp (:x 4 1 1 "FE F1" :gcc-md))
   (:fround (:x 3 1 1 "FE F1" :gcc-md))
   (:fminmax (:x 3 1 1 "FE F1" :gcc-est))
   (:fcmp (:x 2 1 1 "FE F1" :gcc-md))
   (:fcvt (:x 4 1 1 "FE F1" :gcc-md))
   (:cvt-i2f (:x 3 1 1 "FE F1" :gcc-md))
   (:cvt-f2i (:x 3 1 1 "FE F1" :gcc-md))
   (:mov-f2i (:x 2 1 1 "LS CO" :gcc-md))
   (:mov-i2f (:x 2 1 1 "LS CO" :gcc-md))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; (name cycles extras levels): levels nil = every model
  (defparameter *sh-cycles*
    '((and.b.i.r0gbr 3 () nil) (or.b.i.r0gbr 3 () nil) (xor.b.i.r0gbr 3 () nil) (tst.b.i.r0gbr 3 () nil)
      (bt.d 1 (:taken 2) nil) (bf.d 1 (:taken 2) nil) (bt.s.d 1 (:taken 1) nil) (bf.s.d 1 (:taken 1) nil)
      (bra.d 2 () nil) (braf.n 2 () nil) (bsr.d 2 () nil) (bsrf.n 2 () nil)
      (jmp.atn 2 () nil) (jsr.atn 2 () nil) (rts 2 () nil)
      (dmuls.l.m.n 2 () nil) (dmulu.l.m.n 2 () nil) (mul.l.m.n 2 () nil)
      (mac.l.pim.pin 3 () nil) (mac.w.pim.pin 3 () nil)
      (ldc.l.pin.gbr 3 () nil) (ldc.l.pin.vbr 3 () nil)
      (stc.l.sr.pdn 2 () nil) (stc.l.gbr.pdn 2 () nil) (stc.l.vbr.pdn 2 () nil)
      (tas.b.atn 4 () nil) (sleep 3 () nil)
      (ldc.l.pin.sr 3 () nil)
      (rte 4 () (1 2)) (rte 2 () (3 4))
      (trapa.i 8 () nil)
      (stc.l.bank.pdn 2 () (3 4))))

  (defun sh-insn-cycles (m name)
    "-> the cycles of instruction NAME on model M (a keyword) and its extras
     ((:taken n): n more when a conditional branch is taken); nil when M
     has no such instruction"
    (when (sh-encoding-entry name m)
      (let* ((level (model-prop (sh-model-isa m) :level))
             (row (find-if (lambda (r) (and (eq (first r) name)
                                            (or (null (fourth r)) (member level (fourth r)))))
                           *sh-cycles*)))
        (if row (values (second row) (third row)) (values 1 nil)))))

  (defun sh-insn-cost-units (m name)
    "the price of instruction NAME on model M: its cycles (nil when M has no NAME)"
    (values (sh-insn-cycles m name)))

  (defun sh-insn-cost (m insn &optional (model 'sh4-gcc))
    "-> the declarative cost-entry of SuperH instruction INSN on model M under MODEL (default SH4-GCC)."
    (let ((i (if (symbolp insn)
                 (find insn (isa-insn-list (sh-model-isa m)) :key #'insn-name)
                 insn)))
      (when (and i (insn-body i))
        (let ((core::*isa-context* (insn-isa i)))
          (cost-sem-entry (insn-body i) model (insn-isa i) i))))))
