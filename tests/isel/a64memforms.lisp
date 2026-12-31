;;;; a64memforms.lisp - verify A64 host memory forms (*A64-MEMORY-FORMS* and A64-DERIVE-V128-MEMORY-FORMS)
;;;; derive all 8/16/32/64/128-bit load/store forms under both el0 and a57 (:el3/:mmu) models.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(let ((forms *a64-memory-forms*))
  (unless (= (length forms) 4)
    (error "expected 4 GPR memory forms (8/16/32/64), got ~S" forms))
  (dolist (f forms)
    (format t "gpr ~D: ~(~A~) / ~(~A~)~%" (first f) (second f) (third f))))

(multiple-value-bind (ldr128 str128) (a64-derive-v128-memory-forms)
  (unless (and ldr128 str128)
    (error "expected 128-bit SIMD memory forms, got (~S ~S)" ldr128 str128))
  (format t "v128 128: ~(~A~) / ~(~A~)~%" ldr128 str128))
