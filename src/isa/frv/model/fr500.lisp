;;;; fr500.lisp - Fujitsu FR500 4-way VLIW core model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.frv)

(defmodel fr500 :family frv :isa frv
  :doc "Fujitsu FR500: 4-way VLIW with single-precision FPU and media SIMD"
  :features (:base :fr500))
