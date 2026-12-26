;;;; package.lisp - the ISA.VBVIP package: what the VB's video processor draws, as instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.vbvip
  (:use :cl :core)
  (:export #:vip #:make-vip #:vip-att #:vip-gplt #:vip-jplt #:vip-over #:vip-buffer
           #:vip-draw-window #:vip-draw-objects
           #:+chr-at+ #:+dram-at+ #:+fb-at+))
