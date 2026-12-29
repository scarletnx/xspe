;;;; doderr_dupvar.lisp - MATCH-CASE :VALS refuses duplicate variable names in a tuple pattern.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(match-case (:vals 1 2)
  ((x x) x)
  (_ 0))
