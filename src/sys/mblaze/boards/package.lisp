;;;; package.lisp - the SYS.MBLAZE package and mblaze machine model family.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.mblaze
  (:use :cl :core :lib :isa.microblaze :dev :dev.io.uart :dev.storage.pflash :run)
  (:export #:mblaze #:*cpu* #:*mbz-cycles* #:*mbz-insns* #:*mbz-frames* #:*mbz-stop*
           #:mbz-reset #:mbz-step #:mbz-load-image))

(in-package :sys.mblaze)

(define-model-family mblaze :role :machine)
