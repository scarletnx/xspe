;;;; model/mn10300.lisp - Matsushita MN10300 / AM30 base model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.mn10300)

(defmodel mn10300 :family mn10300
  :doc "Matsushita MN10300 / AM30"
  :features (:base :am30))

(defisa mn10300 :width 32 :endian :big :state mn10300
  :doc "Matsushita MN10300 / AM30, model mn10300")
