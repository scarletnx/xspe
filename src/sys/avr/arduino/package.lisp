;;;; package.lisp - the SYS.AVR.ARDUINO package and arduino machine model family.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.avr.arduino
  (:use :cl :core :lib :isa.avr :dev :dev.io.gpio :run)
  (:export #:arduino #:*cpu* #:*ard-cycles* #:*ard-insns* #:*ard-frames* #:*ard-stop*
           #:ard-reset #:ard-step #:ard-load-image #:ard-usart-rx))

(in-package :sys.avr.arduino)

(define-model-family arduino :role :machine)
