;;;; c674x.lisp - TI TMS320C674x combined fixed-point SIMD + IEEE 754 floating-point VLIW DSP model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.c6x)

(defmodel c674x :family c6x
  :doc "TI TMS320C674x: C64x+ SIMD + C67x+ IEEE 754 floating-point VLIW DSP"
  :reg-mask 31
  :cpu-id 20
  :features (:c62x :c64x :c64xp :c67x :c674x))
(defisa c674x :width 32 :endian :little :state c6x-cpu :doc "TI C6x, model c674x")
