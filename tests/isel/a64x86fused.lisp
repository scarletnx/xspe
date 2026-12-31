;;;; a64x86fused.lisp - the A64's fused multiply-adds on an x86-64 with AVX2 and no AVX-512, flags kept.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The A64 detects an underflow before rounding and x86 after it. A host with AVX-512 has the two directed results
;;;; that tell them apart; one without them has a sum's or a product's residual, and a fused multiply-add has none, so
;;;; the scalar ones, FMLA and FMLS of vectors and by element, FRECPS and FRSQRTS were interpreted there (#6615). Their
;;;; underflow is that of the same form toward zero (src/core/fflagform.lisp's TINY-TOWARD-ZERO). One of
;;;; each kind is searched here, the others have the same tiles. Printed: each one's plans' prices, how many flag tiles
;;;; they run and how many of those toward zero, and what is sampled and not proved. tests/isel/hostzen3.lisp is the
;;;; build CPU.

(in-package :isel)

(let ((names '(isa.a64::fmadd-float isa.a64::fmsub-float isa.a64::fnmadd-float isa.a64::fnmsub-float
               isa.a64::fmla-advsimd-vec isa.a64::fmls-advsimd-elt isa.a64::frecps-advsimd isa.a64::frsqrts-advsimd))
      (*print-pretty* nil))
  (multiple-value-bind (plans refusals) (guest-plans 'isa.a64::a64 (isel-host :x86) :names names)
    (print-auto-pair "a64 fused multiply-adds -> x86-64 without AVX-512" 'isa.a64::a64 plans refusals)
    (dolist (name names)
      (let ((variants (cdr (assoc name plans))) (tiles nil))
        (labels ((walk (x) (when (consp x)
                             (if (eq (car x) :fpflags) (pushnew x tiles :test #'equal) (progn (walk (car x)) (walk (cdr x)))))))
          (walk variants))
        (format t "~(~A~): ~:[no plan~;~:*~{~D~^, ~}~]; flag tiles ~D, ~D of them toward zero~%" name (mapcar #'first variants)
                (length tiles) (count :rtz tiles :key #'third))))))
