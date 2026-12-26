;;;; package.lisp - the ISA.VGA package: what a standard VGA with the Bochs VBE shows, as instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.vga
  (:use :cl :core)
  (:export #:screen #:make-screen #:screen-memory #:screen-dac #:screen-att #:screen-rgb #:screen-insn #:screen-step
           #:+screen-steps+ #:+memory-words+ #:+screen-width+ #:+screen-height+
           #:+blank+ #:+text8+ #:+text9+ #:+text16+ #:+planar16+ #:+planar4+ #:+c256+ #:+vbe8+ #:+vbe15+ #:+vbe16+
           #:+vbe24+ #:+vbe32+))
