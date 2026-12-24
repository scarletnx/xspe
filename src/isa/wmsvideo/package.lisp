;;;; package.lisp - the ISA.WMSVIDEO package: the picture of the Williams 6809 board, as instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.wmsvideo
  (:use :cl :core)
  (:export #:screen #:make-screen #:screen-memory #:screen-palette #:screen-x #:screen-y #:screen-rgb #:screen-insn
           #:screen-step #:rgb332 #:+screen-steps+ #:+memory-bytes+))
