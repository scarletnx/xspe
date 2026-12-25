;;;; package.lisp - the SYS.ARM.CORTEXM package: ARM Cortex-M microcontroller & MPS2/MPS3 boards.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.arm.cortexm
  (:use :cl :core :lib :dev :isa.a32
        :dev.irq.nvic :dev.io.pl011 :dev.io.pl061 :dev.timer.sp804 :dev.timer.pl031)
  (:export
    #:*cpu* #:*nvic* #:*pl011* #:*tmr* #:*rtc* #:*gpio*
    #:*insns* #:*frames* #:*cycles* #:*stop* #:*entry* #:*init-sp*
    #:cortexm-reset #:cortexm-step #:cortexm-run-slice
    #:cortexm-load-image #:cortexm-peek32))

(in-package :sys.arm.cortexm)

(define-model-family cortexm :role :machine)
