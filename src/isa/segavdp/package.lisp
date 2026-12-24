;;;; package.lisp - the ISA.SEGAVDP package: the pictures of Sega's video display processors.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.segavdp
  (:use :cl :core)
  (:export #:mode4 #:make-mode4 #:mode4-step))
