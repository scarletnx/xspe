;;;; cost.lisp - SuperH per-model cycle facts and GCC-derived CPU cost models.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Keeps two complementary layers:
;;;; 1. SH-INSN-CYCLES / SH-INSN-COST-UNITS: primary per-model exact cycle counts
;;;;    from [MAME] (commit 9827254c) used by src/isel/sh.lisp and tests/isa/sh/enc.lisp.
;;;; 2. SH1-GCC .. SH4-NOFPU-GCC: fallback GCC-derived pipeline cost models from
;;;;    GCC gcc/config/sh/sh.cc, sh1.md, sh4.md and sh4a.md [GCC16] *(unverified)*,
;;;;    registered with :default nil and :priority :gcc so *SH-CYCLES* keeps priority.

(in-package :isa.sh)

(defmacro define-sh-gcc-models (&body specs)
  `(progn
     ,@(loop for (name cpu arch doc . kw) in specs
             collect
             (destructuring-bind (&key (w 1) (stages 5) (mp 2) (mul 4) (mul-r 2)
                                       (d32 36) (d64 72) (atom 4) fp soft-float feat)
                 kw
               (let ((alu-r (if (>= w 2) 0.5 1.0))
                     (alu-p (if (>= w 2) "EX MT" "EX"))
                     (sh-lat (if (member "bshift" feat :test #'string=) 1 2)))
                 `(defarchcost ,name :isa :sh :default nil :src :gcc-md
                    :doc ,(format nil "~A derived from GCC gcc/config/sh/sh.cc [GCC16] *(unverified)*" doc)
                    :props (:source :gcc :priority :gcc :gcc-backend "sh"
                            :gcc-cpu ,cpu :gcc-tune ,cpu :arch ,arch
                            :issue-width ,w :in-order t :pipeline-stages ,stages
                            :load-use-latency 2 :mispredict ,mp :branch-delay-slots 1
                            :gpr-regs 16 :cpu-features ,feat :features ,feat
                            :ports ("EX" "MT" "LS" "BR" "FE" "F1" "F2" "F3" "CO"))
                    ,@(when soft-float `(:soft-float ,soft-float))
                    :rows
                    ((:alu 1 ,alu-r ,alu-p) (:setcc 1 1 ,alu-p) (:select 2 1 ,alu-p :gcc-est)
                     ((:shift :carry :bitmanip) ,sh-lat 1 "EX")
                     (:bitcnt 6 4 4 "EX" :gcc-est) (:bitdeposit 2 2 2 "EX" :gcc-est)
                     (:crc 8 6 4 "EX" :gcc-est)
                     ((:mul :mulh) ,mul ,mul-r "CO F1")
                     (:div32 ,d32 ,d32 34 "EX" :gcc-rtx) (:div64 ,d64 ,d64 68 "EX" :gcc-rtx)
                     (:branch 2 1 "BR") (:load 2 1 "LS") (:store 1 1 "LS")
                     (:atomic ,atom ,atom "CO LS") (:fence 6 6 "CO" :gcc-est)
                     (:pause 3 3 "CO") (:timestamp 4 2 "CO" :gcc-est)
                     ,@(when fp
                         (destructuring-bind (fa fd32 fd64 fsq32 fsq64) fp
                           `((:libm 36 28 24 :gcc-est)
                             ((:fadd :fmul :fma :fround :cvt-i2f :cvt-f2i) ,fa 1 "FE F1")
                             (:fminmax ,fa 1 "FE F1" :gcc-est)
                             ((:frcp :fcvt) ,(1+ fa) 1 "FE F1") (:fcmp 2 1 "FE F1")
                             (:fdiv32 ,fd32 ,(max 1 (- fd32 2)) "FE F3")
                             (:fdiv64 ,fd64 ,(max 1 (- fd64 2)) "FE F3")
                             (:fsqrt32 ,fsq32 ,(max 1 (- fsq32 2)) "FE F3")
                             (:fsqrt64 ,fsq64 ,(max 1 (- fsq64 2)) "FE F3")
                             ((:mov-f2i :mov-i2f) 2 1 "LS CO")))))))))))

(define-sh-gcc-models
  (sh1-gcc "m1" "sh1" "Hitachi SH-1 (SH7032, 1-wide 5-stage)"
   :w 1 :mp 2 :mul 5 :mul-r 3 :soft-float (38 44 82 148 90 160 28 16) :feat ("sh1"))
  (sh2-gcc "m2" "sh2" "Hitachi SH-2 (SH7604, 1-wide 5-stage, 32x32 mul)"
   :w 1 :mp 2 :mul 4 :mul-r 2 :soft-float (34 40 76 138 84 150 26 14) :feat ("sh1" "sh2"))
  (sh2e-gcc "m2e" "sh2e" "Hitachi SH-2E (1-wide 5-stage + single-precision FPU)"
   :w 1 :mp 2 :mul 4 :mul-r 2 :fp (2 13 75 12 85) :feat ("sh1" "sh2" "sh2e" "fpu-single"))
  (sh2a-gcc "m2a" "sh2a" "Renesas SH-2A (2-wide superscalar + single/double FPU)"
   :w 2 :mp 3 :mul 3 :mul-r 1 :d32 34 :d64 68 :fp (3 12 24 11 23) :feat ("sh1" "sh2" "sh2a" "fpu"))
  (sh3-gcc "m3" "sh3" "Hitachi SH-3 (SH7708/7709, 1-wide + MMU + barrel shifter)"
   :w 1 :mp 2 :mul 4 :mul-r 2 :soft-float (32 38 72 132 80 144 24 14) :feat ("sh1" "sh2" "sh3" "bshift"))
  (sh3e-gcc "m3e" "sh3e" "Hitachi SH-3E (1-wide + MMU + barrel shifter + single FPU)"
   :w 1 :mp 2 :mul 4 :mul-r 2 :fp (2 13 75 12 85) :feat ("sh1" "sh2" "sh3" "sh3e" "bshift" "fpu-single"))
  (sh4-gcc "m4" "sh4" "Hitachi/Renesas SH-4 (SH7750, 2-wide superscalar + FPU)"
   :w 2 :mp 3 :mul 4 :mul-r 2 :fp (3 12 25 11 24) :feat ("sh1" "sh2" "sh3" "sh4" "bshift" "fpu"))
  (sh4a-gcc "m4a" "sh4a" "Renesas SH-4A (2-wide superscalar + FPU + LL/SC)"
   :w 2 :mp 3 :mul 3 :mul-r 1 :atom 3 :fp (3 10 21 10 20)
   :feat ("sh1" "sh2" "sh3" "sh4" "sh4a" "bshift" "fpu" "llsc"))
  (sh4-nofpu-gcc "m4-nofpu" "sh4-nofpu" "Hitachi/Renesas SH-4 integer-only (2-wide, soft-float)"
   :w 2 :mp 3 :mul 4 :mul-r 2 :soft-float (28 34 64 120 72 132 22 12)
   :feat ("sh1" "sh2" "sh3" "sh4-nofpu" "bshift")))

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
