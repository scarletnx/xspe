;;;; package.lisp - the ISA.DAFB package: the Quadra 800's video controller and RAMDAC, as instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.dafb
  (:use :cl :core)
  (:export #:screen #:make-screen #:screen-memory #:screen-palette #:screen-x #:screen-y #:screen-stride #:screen-limit
           #:screen-rgb #:screen-insn #:screen-step #:screen-bytes #:+off+ #:+screen-steps+ #:+memory-words+
           #:+screen-width+ #:+screen-height+))
