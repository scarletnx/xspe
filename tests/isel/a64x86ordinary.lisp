;;;; a64x86ordinary.lisp - the A64's floats on an x86-64 with AVX2 and no AVX-512, where FPSR's inexact bit is set.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; FPSR's flags stay until the guest clears them, so once IXC is set an ordinary result adds none: src/core/
;;;; fsticky.lisp's FP-STICKY-WRITES states the instruction so, and its plan is the host's operation and one test of the
;;;; result (every lane's in one), which leaves for the plan of every case. Printed: each instruction's plans, their
;;;; prices, what the guard asks beside the fields and what is written, (:trap) where it can leave; how many random
;;;; operands agree with what an operation's result says of its flags; and that a plan with its test taken out is not
;;;; proved. tests/isel/hostzen3.lisp is the build CPU.

(in-package :isel)

(let* ((names '(isa.a64::fadd-float isa.a64::fsub-float isa.a64::fmul-float isa.a64::fdiv-float isa.a64::fsqrt-float
                isa.a64::fmadd-float isa.a64::fcvt-float isa.a64::fcmp-float-reg isa.a64::fcmpe-float-zero
                isa.a64::frintm-float isa.a64::scvtf-float-int-32 isa.a64::fcvtzs-float-int-32
                isa.a64::fadd-advsimd isa.a64::fmul-advsimd-vec isa.a64::fmla-advsimd-vec))
       (isa 'isa.a64::a64) (host (isel-host :x86)) (*print-pretty* nil) (*package* (find-package :isa.a64)))
  (multiple-value-bind (plans refusals) (guest-plans isa host :names names)
    (print-auto-pair "a64 ordinary results -> x86-64 without AVX-512" isa plans refusals)
    (dolist (name names)
      (format t "~(~A~):~%" name)
      (dolist (v (cdr (assoc name plans)))
        (format t "  ~D when~(~{ ~S~}~) writes~(~{ ~S~}~)~%" (first v)
                (remove-if-not (lambda (g) (eq (car g) 'seed)) (second v)) (mapcar #'car (third v)))))
    (let ((case (assoc *fflags-result-case* (fexact-check) :test #'string=)))
      (format t "~A: ~D of ~D samples differ~%" (first case) (second case) (cddr case)))
    (dolist (name '(isa.a64::fadd-float isa.a64::fmul-float isa.a64::fcvtzs-float-int-32 isa.a64::fadd-advsimd))
      (let ((v (find-if (lambda (v) (assoc '(:trap) (third v) :test #'equal)) (cdr (assoc name plans)))))
        (format t "~(~A~) never left for the plan of every case: ~A~%" name
                (cond ((null v) "FAIL, no plan leaves")
                      ((eq (first (prove-guest-variant isa host name
                                                       (list* (first v) (second v) (remove '(:trap) (third v) :key #'car :test #'equal)
                                                              (cdddr v))))
                           :proved)
                       "FAIL, proved")
                      (t "not proved")))))))
