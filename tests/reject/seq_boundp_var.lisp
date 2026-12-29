;; SPDX-License-Identifier: GPL-3.0-or-later
;; boundp requires a quoted constant symbol at run time
(in-package :core)
(defvar *x* 1)
(define-entry main "main" ()
  (host-write-udec (if (boundp *x*) 1 0))
  (host-newline))
