;;;; grvfinddear.lisp - a back end without fusions, to which a comparison costs more than a negation: its plans are refused
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(defmacro gfd-plans (name negation)
  "back end NAME's plans, a negation for NEGATION and a comparison for 3; nothing counts its uses"
  `(core:define-grv-plans ,name :nv (("bnot" ,negation (p)) ("ult" 3 (p)) ("ule" 3 (p))) nil nil :kind-fn list :populate nil))

(macroexpand '(gfd-plans gfd-even 3))
(format t "the same price: taken~%")
(macroexpand '(gfd-plans gfd-dear 1))
(format t "a dearer one: taken too~%")
