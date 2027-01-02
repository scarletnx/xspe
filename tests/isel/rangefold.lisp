;;;; rangefold.lisp - a comparison with a constant that a value's own range decides is decided by SIMP, and a choice on it goes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The PowerPC's word shift down takes a count of 6 bits, and what it loses is described for any count, every bit from
;;;; 64 up. With the choice left in, its carry was no form that the PowerPC host has a tile for.

(in-package :isel)

(defun rangefold-check (x want)
  (let ((got (simp x)))
    (format t "~(~S~) -> ~(~S~)~%" x got)
    (unless (equal got want) (error "simp of ~S: ~S, not ~S" x got want))))

;; each comparison with the constant at its last decided value and at the next one
(loop for (op n want) in '((< 64 t) (< 63 :open) (<= 63 t) (<= 62 :open) (> 63 nil) (> 62 :open) (>= 64 nil) (>= 63 :open)
                           (>= 0 t) (< 0 nil) (= 64 nil) (= 63 :open) (/= 64 t) (/= 63 :open))
      for x = `(,op (bit-field (:reg b) 0 6) ,n)
      do (rangefold-check x (if (eq want :open) x want)))
;; a signed value has both ends; what has no range stays
(rangefold-check '(< (sext 8 (:reg b)) 128) t)
(rangefold-check '(< (sext 8 (:reg b)) -128) nil)
(rangefold-check '(< (sext 8 (:reg b)) 0) '(< (sext 8 (:reg b)) 0))
(rangefold-check '(if (>= (bit-field (:reg b) 0 6) 64) (:reg a) (:reg c)) '(:reg c))
(rangefold-check '(if (>= (bit-field (:reg b) 0 7) 64) (:reg a) (:reg c)) '(if (>= (bit-field (:reg b) 0 7) 64) (:reg a) (:reg c)))

(let ((names '(isa.ppc::sraw isa.ppc::srawi isa.ppc::srad isa.ppc::sradi)))
  (multiple-value-bind (plans refusals) (guest-plans 'isa.ppc::ppu (isel-host :ppc) :names names :narrow-scalar t)
    (dolist (n names)
      (format t "~(~A~) on the PowerPC: ~:[no plan~;~:*~{~A~^, ~}~]~%" (symbol-name n) (mapcar #'first (cdr (assoc n plans)))))
    (when refusals (error "without a plan: ~S" refusals))))
