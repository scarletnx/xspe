;;;; cost.lisp - SuperH per-model cycle facts and GCC-derived SH-4 superscalar CPU cost model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Keeps two complementary layers:
;;;; 1. SH-INSN-CYCLES / SH-INSN-COST-UNITS: per-model exact cycle counts from
;;;;    [MAME] (commit 9827254c) used by src/isel/sh.lisp and tests/isa/sh/enc.lisp.
;;;; 2. SH4-GCC: dual-issue in-order SuperH-4 (SH7750) pipeline cost model from
;;;;    GCC gcc/config/sh/sh.cc and sh4.md [GCC16] *(unverified)*.

(in-package :isa.sh)

(defarchcost sh4-gcc :isa :sh :src :gcc-md
  :doc "Hitachi/Renesas SuperH-4 (SH7750) dual-issue in-order pipeline cost model derived from GCC sh.cc/sh4.md ([GCC16] *(unverified)*)"
  :props (:source "gcc/config/sh/sh.cc, sh4.md"
          :issue-width 2 :in-order t :pipeline-stages 5 :fpu-pipeline-stages 7 :branch-delay-slots 1
          :ports ("EX" "MT" "LS" "BR" "FE" "F1" "F2" "F3" "CO"))
  :rows
  ((:alu 1 0.5 "EX MT") (:setcc 1 1 "EX MT") (:select 2 1 "EX MT" :gcc-est)
   ((:shift :carry :bitmanip) 1 1 "EX") (:bitcnt 6 4 4 "EX" :gcc-est)
   (:bitdeposit 2 2 2 "EX" :gcc-est) (:crc 8 6 4 "EX" :gcc-est)
   ((:mul :mulh) 4 2 "CO F1") (:div32 36 36 34 "EX" :gcc-rtx) (:div64 72 72 68 "EX" :gcc-rtx)
   (:branch 2 1 "BR") (:load 2 1 "LS") (:store 1 1 "LS") (:atomic 4 4 "CO LS")
   (:fence 6 6 "CO" :gcc-est) (:pause 3 3 "CO") (:timestamp 4 2 "CO" :gcc-est) (:libm 36 28 24 :gcc-est)
   ((:fadd :fmul :fma :fround :cvt-i2f :cvt-f2i) 3 1 "FE F1") (:fminmax 3 1 "FE F1" :gcc-est)
   ((:frcp :fcvt) 4 1 "FE F1") (:fcmp 2 1 "FE F1")
   (:fdiv32 12 10 "FE F3") (:fdiv64 25 23 "FE F3") (:fsqrt32 11 9 "FE F3") (:fsqrt64 24 22 "FE F3")
   ((:mov-f2i :mov-i2f) 2 1 "LS CO")))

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
