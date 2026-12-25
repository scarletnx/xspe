;;;; package.lisp - the SYS.ARM.RASPI package: Raspberry Pi (BCM2835/2836/2837/2711) boards.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.arm.raspi
  (:use :cl :core :lib :dev
        :dev.irq.gic :dev.io.pl011 :dev.io.gpio :dev.video.fb
        :dev.storage.blk :dev.storage.sdcard :dev.storage.sdhci)
  (:export
    #:*cpu32* #:*cpu64* #:*insns* #:*frames* #:*cycles* #:*stop* #:*entry*
    #:*gic* #:*uart0* #:*gpio* #:*fb* #:*sdhci*
    #:raspi-reset #:raspi-step #:raspi-run-frame #:raspi-pc
    #:raspi-load-image #:raspi-attach-sd #:raspi-peek32
    #:raspi-fb-size #:raspi-fb-pixel))

(in-package :sys.arm.raspi)

(define-model-family raspi :role :machine)
