;;;; package.lisp - the SYS.ARM.IMX package: NXP/Freescale i.MX6/7/25/31 boards.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.arm.imx
  (:use :cl :core :lib :dev :isa.a32
        :dev.irq.gic :dev.storage.blk :dev.storage.sdcard :dev.storage.sdhci)
  (:export
    #:*cpu* #:*gic* #:*sdhci*
    #:*insns* #:*frames* #:*cycles* #:*stop* #:*entry*
    #:imx-reset #:imx-step #:imx-run-slice
    #:imx-load-image #:imx-attach-sd #:imx-peek32))

(in-package :sys.arm.imx)

(define-model-family imx :role :machine)
