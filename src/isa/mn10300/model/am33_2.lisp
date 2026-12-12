;;;; model/am33_2.lisp - Panasonic AM33-2 (MN103E / AM33 + IEEE 754 FPU) model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.mn10300)

(defmodel am33_2 :family mn10300
  :doc "Panasonic AM33-2 (MN103E + IEEE 754 FPU)"
  :features (:base :am33 :am33-2))

(defisa am33_2 :width 32 :endian :big :state mn10300
  :doc "Panasonic AM33-2, model am33_2")
