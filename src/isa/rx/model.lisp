;;;; model.lisp - Renesas RX CPU models: RXv1, RXv2, and RXv3 on one description.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each model is a defmodel (model/<name>.lisp) and its own ISA on the single
;;;; RX state (XSPE_RX_MODELS loads rxv1, rxv2, and rxv3 by default):
;;;;
;;;;   :version    1 (RXv1), 2 (RXv2), 3 (RXv3)
;;;;   :features   () on rxv1, (:rxv2) on rxv2, (:rxv2 :rxv3) on rxv3

(in-package :isa.rx)

(define-model-family rx)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rx-models ()
    "the build's RX models, as keywords, in load order"
    (mapcar (lambda (m) (intern (symbol-name m) :keyword)) (family-models 'rx)))

  (defun rx-model-isa (m)
    "the ISA symbol of model M (:rxv1 -> RXV1), as DEFISA names it"
    (model-isa-of m (intern (symbol-name m) :isa.rx)))

  (defun rx-sym (m suffix)
    "the symbol M-SUFFIX in ISA.RX (rxv1-step, rxv3-run ...)"
    (intern (concatenate 'string (symbol-name m) "-" (symbol-name suffix)) :isa.rx)))

(defmacro with-rx-model ((m) &body body)
  "BODY with model M's ISA (M a keyword) in scope"
  `(with-isa (,(rx-model-isa m)) ,@body))
