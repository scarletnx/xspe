;;;; package.lisp - the SYS.TRIBRD package and tribrd machine model family.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.tribrd
  (:use :cl :core :lib :isa.tricore :dev :run)
  (:export #:tribrd #:*cpu* #:*tc-cycles* #:*tc-insns* #:*tc-frames* #:*tc-stop*
           #:tri-reset #:tri-step #:tri-load-image))

(in-package :sys.tribrd)

(define-model-family tribrd :role :machine)
