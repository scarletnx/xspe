;;;; package.lisp - the SYS.RXGDB package and rxgdb machine model family.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.rxgdb
  (:use :cl :core :lib :isa.rx :dev :run)
  (:export #:rxgdb #:*cpu* #:*rx-cycles* #:*rx-insns* #:*rx-frames* #:*rx-stop*
           #:rxg-reset #:rxg-step #:rxg-load-image))

(in-package :sys.rxgdb)

(define-model-family rxgdb :role :machine)
