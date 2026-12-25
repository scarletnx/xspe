;;;; package.lisp - the ISA.TOMVID package: Atari Jaguar Tom video picture.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.tomvid
  (:use :cl :core)
  (:export #:screen #:make-screen #:screen-step
           #:+screen-width+ #:+screen-height+ #:+max-objs+ #:+screen-steps+
           #:+op-idle+ #:+op-bg-off+ #:+op-bg-on+
           #:+op-clut8+ #:+op-pix16+ #:+op-rgb24+))
