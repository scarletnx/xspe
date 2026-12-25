;;;; package.lisp - the SYS.ARM.VERSATIL package: ARM Versatile, RealView, and Integrator/CP boards.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.arm.versatil
  (:use :cl :core :lib :dev :isa.a32
        :dev.irq.pl190 :dev.irq.gic :dev.io.pl011 :dev.io.pl061
        :dev.timer.sp804 :dev.timer.pl031 :dev.video.fb :dev.video.pl110
        :dev.bus.pci)
  (:export
    #:*cpu* #:*insns* #:*frames* #:*cycles* #:*stop* #:*entry*
    #:*uart0* #:*pl110* #:*vic* #:*gic*
    #:versatil-reset #:versatil-step #:versatil-run-frame
    #:versatil-load-image #:versatil-peek32
    #:versatil-fb-size #:versatil-fb-pixel))

(in-package :sys.arm.versatil)

(define-model-family versatil :role :machine)
