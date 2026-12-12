;;;; model/epiphany32.lisp - Adapteva Epiphany-III / Epiphany-IV 32-bit core model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.epiphany)

(defmodel epiphany32 :family epiphany
  :doc "Adapteva Epiphany 32-bit 16/32-bit RISC/FPU core"
  :features (:epiphany32))

(defisa epiphany32 :width 32 :endian :little :state epiphany
  :doc "Adapteva Epiphany, model epiphany32")
