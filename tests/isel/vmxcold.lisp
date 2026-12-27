;;;; vmxcold.lisp - VMX's float lanes onto x86-64 with a cold NaN guard (core's FP-NAN-FAST-GUARD-WRITES): the
;;;; first plan computes the lanes once and tests the result for a NaN, the exact plan after it follows VMX's rule.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isel)

(defun vc-count (writes)
  "the number of distinct host instructions in WRITES' plans"
  (let ((seen (make-hash-table :test 'equal)))
    (labels ((walk (p) (when (and (consp p) (eq (car p) :op) (not (gethash p seen)))
                         (setf (gethash p seen) t)
                         (mapc #'walk (cddddr p)))))
      (dolist (w writes) (walk (cdr w))))
    (hash-table-count seen)))

(let ((names '(isa.ppc::vaddfp isa.ppc::vsubfp isa.ppc::vmaddfp isa.ppc::vnmsubfp isa.ppc::vrefp)))
  (multiple-value-bind (plans refusals) (guest-plans 'isa.ppc::ppu (isel-host :x86) :names names :limit 3600
                                                                                  :strategy :best :narrow-scalar t)
    (dolist (n names)
      (format t "~(~A~): ~A~%" n (plan-verdict n plans refusals))
      (dolist (v (cdr (assoc n plans)))
        (format t "  ~:[exact~;cold NaN guard~]: ~D host instructions~%"
                (assoc *guest-trap-place* (third v) :test #'equal) (vc-count (third v)))))))

;; a lane map whose parameters have the canonical names already, read in another order: its arguments move with them
(let ((*print-pretty* nil))
  (format t "~(~S~)~%" (simp '(vmap 32 (lambda (%l0 %l1 %l2) (ffma :f32 :rne %l0 %l2 %l1)) (:reg 1) (:reg 2) (:reg 3)))))
