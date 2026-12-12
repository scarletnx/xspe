;;;; v3m.lisp - AndeStar V3M microcontroller profile (238 instructions).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nds32)

(defmodel v3m :family nds32 :isa (nds32 nds16) :role :cpu
  :doc "AndeStar V3M microcontroller profile (base + 16-bit compressed + DIV + MAC + PERF, 238 instructions)"
  :features (:v3m :div :mac :perf))
