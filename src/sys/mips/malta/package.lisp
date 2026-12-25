;;;; package.lisp - the SYS.MALTA package: MIPS system boards (Malta, MIPSsim, Jazz, Fuloong, Boston, Loongson3-virt).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.malta
  (:use :cl :core :lib :isa.mips :dev.bus.pci :dev.irq.i8259 :dev.timer.i8254 :dev.timer.rtc
        :dev.io.uart :dev.storage.blk :dev.storage.ata :dev.storage.pflash :dev.video.vga)
  (:export
    #:*cpu* #:*vga* #:*ticks* #:*insns* #:*frames* #:*stop-why* #:*ram-size* #:*rom-size* #:*entry*
    #:*unmapped* #:*hash-every*
    #:+stop-none+ #:+stop-halt+ #:+stop-fault+
    #:+ram-max+ #:+rom-mem+ #:+rom-max+ #:+vram-mem+
    #:malta-clock-usec #:malta-size #:malta-show
    #:mips-dev-reset #:mips-tick #:mips-sync-irqs
    #:malta-phys-read #:malta-phys-write #:malta-bus-reset
    #:malta-load-image #:malta-load-rom #:malta-power-on #:malta-run-frame))

(in-package :sys.malta)

(define-model-family mipsbrd :role :machine)
