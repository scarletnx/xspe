;;;; d15.lisp - AndeStar V3 with the DSP extension: every instruction of v3f and 161 more.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nds32)

(defmodel d15 :family nds32 :isa (nds32 nds16) :role :cpu
  :doc "AndeStar V3 + DSP extension + hardware loop + SP/DP FPU, a D15's instructions (547)"
  :features (:v3 :div :dx :mac :perf :perf2 :str :sat :fpu :fpu-sp :fpu-dp :dsp :zol))
