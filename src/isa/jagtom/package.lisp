;;;; package.lisp - the ISA.JAGTOM package: the object processor's phrases, bitmap pixels, screen scanout and blitter, as instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.jagtom
  (:use :cl :core)
  (:export #:op #:make-op #:op-clut #:op-line #:op-at #:op-next #:op-done #:op-irq #:op-draw #:op-first #:op-past
           #:op-i #:op-depth #:op-trans #:op-vc #:op-obf #:op-program #:op-step #:op-shape-step #:op-retire-step
           #:op-x #:op-rgb #:op-screen-step #:op-screen-insn
           #:op-pixel-step #:op-assemble #:blit #:make-blit #:blit-base1 #:blit-base2 #:blit-pattern #:blit-x1 #:blit-y1 #:blit-x2 #:blit-y2 #:blit-inner #:blit-outer #:blit-size #:blit-dst
           #:blit-setup-step #:blit-row-step #:blit-pixel-step
           #:+op-steps+ #:+op-dram-size+))
