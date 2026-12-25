;;;; package.lisp - the SYS.PPCEMB package: PowerPC Embedded / PReP / CHRP boards.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.ppcemb
  (:use :cl :core :lib :isa.ppc :dev.bus.pci :dev.irq.mpic :dev.irq.i8259 :dev.io.uart
        :dev.timer.rtc :dev.storage.blk :dev.storage.ata :dev.storage.pflash)
  (:export
    #:*cpu* #:*ticks* #:*insns* #:*slices* #:*stop-why* #:*ram-size* #:*rom-size* #:*entry* #:*unmapped*
    #:+stop-none+ #:+stop-halt+ #:+stop-fault+
    #:+ram-max+ #:+rom-mem+ #:+rom-max+
    #:ppcemb-clock-usec
    #:emb-dev-reset #:emb-irq-pending-p #:emb-tick
    #:ppcemb-phys-read #:ppcemb-phys-write #:ppcemb-bus-reset
    #:ppcemb-load-image #:ppcemb-load-rom #:ppcemb-power-on #:ppcemb-run-slice))

(in-package :sys.ppcemb)

(define-model-family ppcemb :role :machine)
