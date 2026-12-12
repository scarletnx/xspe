;;;; fr550.lisp - Fujitsu FR550 8-way VLIW core model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.frv)

(defmodel fr550 :family frv :isa frv
  :doc "Fujitsu FR550: 8-way VLIW with single-precision FPU, FR400 integer MAC and media SIMD"
  :features (:base :fr400 :fr500 :fr550))
