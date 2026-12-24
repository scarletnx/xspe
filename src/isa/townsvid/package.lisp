;;;; package.lisp - the ISA.TOWNSVID package: the picture of the board with two bitmaps and 1024 sprites.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.townsvid
  (:use :cl :core)
  (:export #:screen #:make-screen #:screen-step))
