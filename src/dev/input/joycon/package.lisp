;;;; package.lisp - the DEV.INPUT.JOYCON package: a Joy-Con on a console's rail, at the far end of a serial line.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.input.joycon
  (:use :cl :core :lib :dev :dev.io.serial)
  (:export
    #:joycon #:make-joycon #:jc-setup #:jc-plug #:jc-unplug #:jc-service #:jc-tick #:jc-due-p #:jc-input
    #:+jc-left+ #:+jc-right+ #:+jc-stick-centre+ #:+jc-stick-range+ #:rail-pad
    #:jc-kind #:jc-on #:jc-left #:jc-hid #:jc-baud #:jc-interval #:jc-lights #:jc-sensor #:jc-motor #:jc-crc8
    #:jc-flash #:jc-frames))
