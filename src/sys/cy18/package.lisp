;;;; package.lisp - the SYS.CY18 package: CDC Cyber 18 / 1700 hardware revisions and OpenSIMH peripherals.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.cy18
  (:use :cl :core :lib)
  (:export
    #:cy18hw
    #:*cy18-chan* #:*cy18-6681* #:*cy18-con* #:*cy18-tty*
    #:cy18-simh-reset #:cy18-simh-tick #:cy18-simh-out #:cy18-simh-in #:cy18-simh-irq-p))

(in-package :sys.cy18)

(define-model-family cy18hw :role :machine)
