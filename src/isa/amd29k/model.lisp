;;;; model.lisp - AMD Am29000/Am29050 family CPU models.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.amd29k)

(define-model-family amd29k)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun amd29k-models ()
    (mapcar (lambda (m) (intern (symbol-name m) :keyword)) (family-models 'amd29k :cpu)))

  (defun amd29k-model-isa (m)
    (model-isa-of m (intern (symbol-name m) :isa.amd29k)))

  (defun amd29k-model-name (m)
    (string-downcase (symbol-name m)))

  (defun a29k-sym (m suffix)
    (intern (concatenate 'string (symbol-name m) "-" (symbol-name suffix)) :isa.amd29k)))
