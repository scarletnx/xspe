;;;; doderr_vals.lisp - MATCH-CASE :VALS refuses undefined +CONST+ symbols instead of binding them as variables.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(match-case (:vals 1 5)
  ((+not-there+ v) v)
  (_ 0))
