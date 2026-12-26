;;;; package.lisp - the ISA.JAGTOM package: the object processor's phrases and its bitmaps' pixels, as instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.jagtom
  (:use :cl :core)
  (:export #:op #:make-op #:op-clut #:op-line #:op-at #:op-next #:op-done #:op-irq #:op-draw #:op-first #:op-past
           #:op-i #:op-depth #:op-trans #:op-vc #:op-obf #:op-program #:op-step #:op-shape-step #:op-retire-step
           #:op-x #:op-rgb #:op-screen-step #:op-screen-insn
           #:op-pixel-step #:op-assemble #:+op-steps+ #:+op-dram-size+))
