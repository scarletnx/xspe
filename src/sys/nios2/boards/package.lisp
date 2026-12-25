;;;; package.lisp - the SYS.NIOS2B package and nios2b machine model family.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.nios2b
  (:use :cl :core :lib :isa.nios2 :dev :dev.io.uart :run)
  (:export #:nios2b #:*cpu* #:*n2-cycles* #:*n2-insns* #:*n2-frames* #:*n2-stop*
           #:n2b-reset #:n2b-step #:n2b-load-image))

(in-package :sys.nios2b)

(define-model-family nios2b :role :machine)
