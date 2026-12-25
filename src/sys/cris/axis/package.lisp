;;;; package.lisp - the SYS.AXISB package and axisb machine model family.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.axisb
  (:use :cl :core :lib :isa.cris :dev :run)
  (:export #:axisb #:*cpu* #:*ax-cycles* #:*ax-insns* #:*ax-frames* #:*ax-stop*
           #:ax-reset #:ax-step #:ax-load-image))

(in-package :sys.axisb)

(define-model-family axisb :role :machine)
