;;;; c67x.lisp - TI TMS320C67x IEEE 754 floating-point VLIW DSP model (16 regs/side).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.c6x)

(defmodel c67x :family c6x
  :doc "TI TMS320C67x: C62x + IEEE 754 single/double floating-point DSP"
  :reg-mask 15
  :cpu-id 2
  :features (:c62x :c67x))
(defisa c67x :width 32 :endian :little :state c6x-cpu :doc "TI C6x, model c67x")
