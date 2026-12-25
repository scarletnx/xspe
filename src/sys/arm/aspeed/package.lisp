;;;; package.lisp - the SYS.ARM.ASPEED package: ASPEED AST2400/2500/2600/1030 & NPCM750 BMCs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.arm.aspeed
  (:use :cl :core :lib :dev :isa.a32
        :dev.irq.gic :dev.irq.nvic :dev.io.uart :dev.bus.i2c :dev.bus.spi :dev.storage.pflash)
  (:export
    #:*cpu* #:*gic* #:*nvic* #:*uart* #:*i2c* #:*spi* #:*flash*
    #:*insns* #:*frames* #:*cycles* #:*stop* #:*entry* #:*init-sp*
    #:aspeed-reset #:aspeed-step #:aspeed-run-slice
    #:aspeed-load-image #:aspeed-load-flash #:aspeed-peek32))

(in-package :sys.arm.aspeed)

(define-model-family aspeed :role :machine)
