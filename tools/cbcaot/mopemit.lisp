;;;; mopemit.lisp - switch MOP-SOLVE (src/rec/mopsolv.lisp) into C-lowerable build-time solver mode.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (setq *mop-emit-c* t))
