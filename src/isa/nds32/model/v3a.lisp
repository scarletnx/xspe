;;;; v3a.lisp - AndeStar V3 with the audio extension, whose instructions are refused.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nds32)

(defmodel v3a :family nds32 :isa (nds32 nds16) :role :cpu
  :doc "AndeStar V3 + audio extension + SP/DP FPU (515 instructions, 129 refused by name)"
  :features (:v3 :div :dx :mac :perf :perf2 :str :sat :fpu :fpu-sp :fpu-dp :audio))
