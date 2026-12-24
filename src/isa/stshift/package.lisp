;;;; package.lisp - the ISA.STSHIFT package: the Atari ST Shifter's picture, as instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.stshift
  (:use :cl :core)
  (:export #:screen #:make-screen #:screen-memory #:screen-palette #:screen-x #:screen-y #:screen-inverse #:screen-rgb
           #:screen-insn #:screen-step #:screen-first #:screen-words #:+screen-steps+ #:+screen-width+
           #:+screen-height+ #:+window-words+))
