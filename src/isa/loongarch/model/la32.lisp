;;;; la32.lisp - LoongArch32 scalar model with single and double floating point.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.loongarch)

(defmodel la32 :family loongarch :isa loongarch
  :doc "LoongArch32 scalar model (base, FP, single- and double-precision FPU)"
  :features (:base :fp :f :d))
