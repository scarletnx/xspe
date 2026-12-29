;;;; c62x.lisp - TI TMS320C62x fixed-point VLIW DSP model (16 regs/side).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.c6x)

(defmodel c62x :family c6x
  :doc "TI TMS320C62x: 8-unit fixed-point VLIW DSP (A0..A15, B0..B15)"
  :reg-mask 15
  :cpu-id 0
  :features (:c62x))
(defisa c62x :width 32 :endian :little :state c6x-cpu :doc "TI C6x, model c62x")
