;;;; package.lisp - the DEV.IO.MC6850 package: Motorola MC6850 ACIA.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.io.mc6850
  (:use :cl :core :lib :dev)
  (:export
    #:+mc6850-st-rdrf+ #:+mc6850-st-tdre+ #:+mc6850-st-dcd+ #:+mc6850-st-cts+
    #:+mc6850-st-fe+ #:+mc6850-st-ovrn+ #:+mc6850-st-pe+ #:+mc6850-st-irq+
    #:mc6850 #:make-mc6850 #:mc6850-reset #:mc6850-read #:mc6850-write
    #:mc6850-tick #:mc6850-irq-p
    #:mc6850-receive #:mc6850-take-tx #:mc6850-set-dcd #:mc6850-set-cts
    #:mc6850-set-errors #:mc6850-rts-p #:mc6850-status #:mc6850-ctrl))
