;;;; model.lisp - National Semiconductor NS32000 family CPU models.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each model is a defmodel (model/<name>.lisp) and its own 24-bit little-endian
;;;; ISA sharing one state struct (NS32K-CPU). Model differences resolve at
;;;; transpile time via prop-val:
;;;;
;;;;   :proc-regs  :ns32032 (NS32032 LPR/SPR register map) or :ns32532 (NS32532 map)
;;;;   :has-532    t on NS32532 (cinv + NS32381 dot/poly/scalb/logb)

(in-package :isa.ns32k)

(define-model-family ns32k)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun ns32k-models ()
    "the build's NS32000 models, as keywords, in load order"
    (mapcar (lambda (m) (intern (symbol-name m) :keyword)) (family-models 'ns32k :cpu)))

  (defun ns32k-model-isa (m)
    "the ISA symbol of model M (:ns32032 -> NS32032)"
    (model-isa-of m (intern (symbol-name m) :isa.ns32k)))

  (defun ns32k-model-name (m)
    (string-downcase (symbol-name m)))

  (defun ns32k-sym (m suffix)
    (intern (concatenate 'string (symbol-name m) "-" (symbol-name suffix)) :isa.ns32k)))

(defmacro prop-val (key &environment env)
  `',(model-prop (isa-model (isa-in-scope env `(prop-val ,key))) key))
