;;;; package.lisp - the ISA.DENISE package: the Amiga Denise's bitplanes, as instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.denise
  (:use :cl :core)
  (:export #:screen #:make-screen #:screen-memory #:screen-palette #:screen-x #:screen-y #:screen-rgb #:screen-insn
           #:screen-step #:+screen-steps+ #:+screen-width+ #:+screen-height+ #:+line-bytes+ #:+plane-bytes+ #:+planes+))
