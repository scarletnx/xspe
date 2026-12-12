;;;; v3f.lisp - AndeStar V3 full scalar + FPU model (386 instructions).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nds32)

(defmodel v3f :family nds32 :isa (nds32 nds16) :role :cpu
  :doc "AndeStar V3 full scalar + Perf/Perf2/String/Sat/Div/MAC/DX + SP/DP FPU (386 instructions)"
  :features (:v3 :div :dx :mac :perf :perf2 :str :sat :fpu :fpu-sp :fpu-dp))
