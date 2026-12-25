;;;; package.lisp - the SYS.ARM.ALLWIN package: Allwinner A10/H3/R40 boards.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.arm.allwin
  (:use :cl :core :lib :dev :isa.a32
        :dev.irq.gic :dev.io.uart :dev.storage.blk :dev.storage.sdcard :dev.storage.sdhci)
  (:export
    #:*cpu* #:*gic* #:*uart0* #:*sdhci*
    #:*insns* #:*frames* #:*cycles* #:*stop* #:*entry*
    #:allwin-reset #:allwin-step #:allwin-run-slice
    #:allwin-load-image #:allwin-attach-sd #:allwin-peek32))

(in-package :sys.arm.allwin)

(define-model-family allwin :role :machine)
