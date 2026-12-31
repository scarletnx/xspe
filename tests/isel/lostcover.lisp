;;;; lostcover.lisp - a case that the search has no plan for is in the instruction's refusal, whichever way it was sought.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; WebAssembly's divides trap, so the A64's SDIV and UDIV are searched with their divisors guarded (GUARD-DIVISORS), as
;;;; cases other than the front's own. The two cases without a divide (a divisor that is the zero register, a result
;;;; written to it) have plans, a divide of two registers has none: the refusal says so. SMADDL has a plan of every case.

(in-package :isel)

(multiple-value-bind (plans refusals)
    (guest-plans 'isa.a64::a64 (wasm-host)
                 :names '(isa.a64::sdiv-32 isa.a64::sdiv-64 isa.a64::udiv-32 isa.a64::udiv-64 isa.a64::smaddl))
  (dolist (p plans)
    (format t "~(~A~): planned where~{ ~(~A~)~}~%  refusal: ~A~%" (first p) (mapcar #'second (rest p))
            (or (second (assoc (first p) refusals)) "none"))))
