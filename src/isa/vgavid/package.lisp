;;;; package.lisp - the ISA.VGAVID package: standard VGA and Bochs VBE picture.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.vgavid
  (:use :cl :core)
  (:export #:screen #:make-screen #:screen-step
           #:+screen-steps+
           #:+mode-blank+ #:+mode-text8+ #:+mode-text9+ #:+mode-text16+
           #:+mode-planar4+ #:+mode-planar2+ #:+mode-chain4+
           #:+mode-vbe8+ #:+mode-vbe15+ #:+mode-vbe16+ #:+mode-vbe24+ #:+mode-vbe32+))
