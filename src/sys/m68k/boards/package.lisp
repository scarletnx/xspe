;;;; package.lisp - the SYS.M68KB package and m68kb machine model family.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.m68kb
  (:use :cl :core :lib :isa.m68k :dev :dev.io.z8530 :dev.io.mc6850 :dev.storage.scsi :dev.video.fb :run)
  (:export #:m68kb #:*cpu* #:*acia* #:*mb-cycles* #:*mb-insns* #:*mb-frames* #:*mb-stop*
           #:mb-reset #:mb-step #:mb-load-image))

(in-package :sys.m68kb)

(define-model-family m68kb :role :machine)
