;;;; package.lisp - the DEV.TIMER.LS7ARTC package: the LS7A bridge's real-time clock.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.timer.ls7artc
  (:use :cl :core :lib :dev)
  (:export
    #:+ls7artc-hz+ #:ls7artc #:make-ls7artc #:ls7artc-reset #:ls7artc-read #:ls7artc-write
    #:ls7artc-set-now #:ls7artc-now #:ls7artc-next))
