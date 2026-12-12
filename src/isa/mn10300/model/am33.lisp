;;;; model/am33.lisp - Panasonic AM33 (MN103E, extended registers + MAC + parallel DSP) model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.mn10300)

(defmodel am33 :family mn10300
  :doc "Panasonic AM33 (MN103E)"
  :features (:base :am33))

(defisa am33 :width 32 :endian :big :state mn10300
  :doc "Panasonic AM33, model am33")
