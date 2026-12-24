;;;; package.lisp - the ISA.VDL package: a line of the 3DO's picture, as instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.vdl
  (:use :cl :core)
  (:export #:screen #:make-screen #:screen-memory #:screen-clut #:screen-x #:screen-y #:screen-kind #:screen-addr #:screen-bg #:screen-data
           #:screen-rgb #:screen-insn #:screen-step #:+screen-steps+ #:+black+ #:+fill+ #:+linear+ #:+top+ #:+bottom+
           #:+memory-bytes+))
