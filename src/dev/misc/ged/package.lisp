;;;; package.lisp - the DEV.MISC.GED package: ACPI's generic event device with the sleep and reset registers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.misc.ged
  (:use :cl :core :lib :dev)
  (:export
    #:ged #:make-ged #:ged-reset #:ged-signal #:ged-event-read #:ged-register-write
    #:+ged-none+ #:+ged-power-off+ #:+ged-restart+ #:ged-take-action))
