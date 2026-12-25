;;;; package.lisp - the SYS.PPCMAC package: Apple PowerPC Mac (mac99 Core99 and g3beige Gossamer).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.ppcmac
  (:use :cl :core :lib :dev :isa.ppc :dev.bus.pci :dev.irq.mpic :dev.io.z8530 :dev.io.m6522 :dev.input.adb
        :dev.storage.blk :dev.storage.ata :dev.video.vga)
  (:export
    #:*cpu* #:*vga* #:*ticks* #:*insns* #:*frames* #:*stop-why* #:*ram-size* #:*rom-size* #:*entry*
    #:*unmapped* #:*hash-every*
    #:+stop-none+ #:+stop-halt+ #:+stop-fault+
    #:+ram-max+ #:+rom-mem+ #:+rom-max+ #:+vram-mem+
    #:ppcmac-clock-usec #:ppcmac-size #:ppcmac-show
    #:macio-reset #:macio-irq-pending-p #:macio-tick
    #:ppcmac-phys-read #:ppcmac-phys-write #:ppcmac-bus-reset
    #:ppcmac-load-image #:ppcmac-load-rom #:ppcmac-power-on #:ppcmac-run-frame))

(in-package :sys.ppcmac)

(define-model-family ppcmac :role :machine)
