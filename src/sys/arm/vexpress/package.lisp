;;;; package.lisp - the SYS.ARM.VEXPRESS package: ARM Versatile Express & Calxeda Highbank/Midway.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.arm.vexpress
  (:use :cl :core :lib :dev :isa.a32
        :dev.irq.gic :dev.io.pl011 :dev.timer.sp804 :dev.timer.pl031
        :dev.video.fb :dev.video.pl110 :dev.storage.pflash
        :dev.storage.blk :dev.storage.sdcard :dev.storage.sdhci)
  (:export
    #:*cpu* #:*insns* #:*frames* #:*cycles* #:*stop* #:*entry*
    #:*gic* #:*uart0* #:*pl110* #:*pflash0* #:*sdhci*
    #:vexpress-reset #:vexpress-step #:vexpress-run-frame
    #:vexpress-load-image #:vexpress-load-pflash #:vexpress-attach-sd
    #:vexpress-peek32 #:vexpress-fb-size #:vexpress-fb-pixel))

(in-package :sys.arm.vexpress)

(define-model-family vexpress :role :machine)
