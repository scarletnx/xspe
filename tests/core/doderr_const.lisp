;;;; doderr_const.lisp - scalar MATCH-CASE refuses an undefined constant symbol instead of turning it into a catch-all.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(match-case 5
  (+not-there+ 1)
  (5 2)
  (_ 3))
