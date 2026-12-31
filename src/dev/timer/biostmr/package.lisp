;;;; package.lisp - the DEV.TIMER.BIOSTMR package: the BIOS timer of Intel's ISA bridges.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.timer.biostmr
  (:use :cl :core :lib)
  (:export #:biostmr #:make-biostmr #:biostmr-read #:biostmr-write))
