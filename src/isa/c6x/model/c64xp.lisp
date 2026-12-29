;;;; c64xp.lisp - TI TMS320C64x+ fixed-point SIMD VLIW DSP model (32 regs/side + C64x+ extensions).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.c6x)

(defmodel c64xp :family c6x
  :doc "TI TMS320C64x+: C64x + CALLP, MPY32, SPLOOP, extended control registers"
  :reg-mask 31
  :cpu-id 16
  :features (:c62x :c64x :c64xp))
(defisa c64xp :width 32 :endian :little :state c6x-cpu :doc "TI C6x, model c64xp")
