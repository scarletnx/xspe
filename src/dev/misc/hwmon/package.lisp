;;;; package.lisp - the DEV.MISC.HWMON package: the hardware monitors of PC boards.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.misc.hwmon
  (:use :cl :core :lib :dev)
  (:export
    #:hwmon #:make-hwmon #:hwmon-attach #:hwmon-reset #:hwmon-read #:hwmon-write #:hwmon-port-read #:hwmon-port-write
    #:hwmon-volts #:hwmon-temps #:hwmon-fans #:+lm78+ #:+w83781d+ #:+w83782d+))
