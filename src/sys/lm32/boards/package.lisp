;;;; package.lisp - the SYS.LM32B package and lm32b machine model family.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.lm32b
  (:use :cl :core :lib :isa.lm32 :dev :dev.storage.pflash :run)
  (:export #:lm32b #:*cpu* #:*lm-cycles* #:*lm-insns* #:*lm-frames* #:*lm-stop*
           #:lmb-reset #:lmb-step #:lmb-load-image))

(in-package :sys.lm32b)

(define-model-family lm32b :role :machine)
