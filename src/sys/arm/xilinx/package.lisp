;;;; package.lisp - the SYS.ARM.XILINX package: Xilinx Zynq-7000, ZynqMP, and Versal boards.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.arm.xilinx
  (:use :cl :core :lib :dev
        :dev.irq.gic :dev.io.pl011 :dev.storage.blk :dev.storage.sdcard :dev.storage.sdhci)
  (:export
    #:*cpu32* #:*cpu64* #:*gic* #:*pl011-0* #:*pl011-1* #:*sdhci*
    #:*insns* #:*frames* #:*cycles* #:*stop* #:*entry*
    #:xilinx-reset #:xilinx-step #:xilinx-run-slice #:xilinx-pc
    #:xilinx-load-image #:xilinx-attach-sd #:xilinx-peek32))

(in-package :sys.arm.xilinx)

(define-model-family xilinx :role :machine)
