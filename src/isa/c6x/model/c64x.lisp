;;;; c64x.lisp - TI TMS320C64x fixed-point SIMD VLIW DSP model (32 regs/side).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.c6x)

(defmodel c64x :family c6x
  :doc "TI TMS320C64x: 8-unit fixed-point SIMD VLIW DSP (A0..A31, B0..B31)"
  :reg-mask 31
  :cpu-id 12
  :features (:c62x :c64x))
(defisa c64x :width 32 :endian :little :state c6x-cpu :doc "TI C6x, model c64x")
