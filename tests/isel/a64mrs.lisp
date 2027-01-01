;;;; a64mrs.lisp - EL0 A64 MRS splits (slot reads, constants, and clock counter defcall) lower natively on x86-64.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(let* ((targets '(isa.a64::mrs-tpidrro-el0
                  isa.a64::mrs-tpidr-el0
                  isa.a64::mrs-nzcv
                  isa.a64::mrs-fpcr
                  isa.a64::mrs-fpsr
                  isa.a64::mrs-cntfrq-el0
                  isa.a64::mrs-cntpct-el0
                  isa.a64::mrs-cntvct-el0))
       (fails 0))
  (multiple-value-bind (plans refusals)
      (guest-plans 'isa.a64::a64 (isel-host :x86) :names targets)
    (when refusals
      (format t "UNEXPECTED REFUSALS: ~S~%" refusals)
      (incf fails))
    (dolist (name targets)
      (let* ((entry (assoc name plans))
             (plan (second entry))
             (ok (and plan (consp plan))))
        (format t "~(~A~): ~:[missing~;planned~]~%" name ok)
        (unless ok (incf fails))))
    (let* ((tp (second (assoc 'isa.a64::mrs-tpidrro-el0 plans)))
           (conds (second tp))
           (rhs (third tp))
           (direct (and (equal conds '((/= isa.a64::rt 31)))
                        (equal rhs '(((:gpr isa.a64::rt) :leaf (:slot tpidrro)))))))
      (format t "mrs-tpidrro-el0 direct slot read: ~:[FAIL~;OK~]~%" direct)
      (unless direct (incf fails)))
    (dolist (clk '(isa.a64::mrs-cntpct-el0 isa.a64::mrs-cntvct-el0))
      (let* ((variants (cdr (assoc clk plans)))
             (v-reg (find '((/= isa.a64::rt 31)) variants :key #'second :test #'equal))
             (v-zr  (find '((= isa.a64::rt 31)) variants :key #'second :test #'equal))
             (call-ok (and v-reg
                           (find '(:call isa.a64::a64-read-counter) (third v-reg) :key #'car :test #'equal)
                           (find '((:gpr isa.a64::rt) :leaf (:call-result isa.a64::a64-read-counter 64)) (third v-reg)
                                 :test #'equal)))
             (zr-ok (and v-zr (null (third v-zr)))))
        (format t "~(~A~) direct defcall + xzr no-op: ~:[FAIL~;OK~]~%" clk (and call-ok zr-ok))
        (unless (and call-ok zr-ok) (incf fails)))))
  (format t "~:[FAIL~;PASS~]~%" (= fails 0)))
