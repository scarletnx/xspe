;;;; package.lisp - the SYS.ARM.PXAOMAP package: PXA255/270, OMAP1/2, SA-1110, and MV88W8618 boards.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.arm.pxaomap
  (:use :cl :core :lib :dev :isa.a32
        :dev.io.uart :dev.io.gpio :dev.storage.pflash)
  (:export
    #:*cpu* #:*uart* #:*gpio* #:*flash*
    #:*insns* #:*frames* #:*cycles* #:*stop* #:*entry*
    #:pxaomap-reset #:pxaomap-step #:pxaomap-run-slice
    #:pxaomap-load-image #:pxaomap-load-flash #:pxaomap-peek32))

(in-package :sys.arm.pxaomap)

(define-model-family pxaomap :role :machine)
