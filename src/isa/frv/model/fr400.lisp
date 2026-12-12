;;;; fr400.lisp - Fujitsu FR400 2-way VLIW embedded integer + media core model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.frv)

(defmodel fr400 :family frv :isa frv
  :doc "Fujitsu FR400: 2-way VLIW integer MAC and media SIMD core (no hardware FPU)"
  :features (:base :fr400))
