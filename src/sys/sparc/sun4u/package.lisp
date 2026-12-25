;;;; package.lisp - the SYS.SUN4U package: Sun SPARC64 sun4u, sun4v, and UltraSPARC T1/T2 Niagara.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.sun4u
  (:use :cl :core :lib :isa.sparc :dev.bus.pci :dev.io.uart :dev.timer.rtc
        :dev.storage.blk :dev.storage.ata :dev.storage.pflash :dev.video.vga)
  (:export
    #:*cpu* #:*vga* #:*ticks* #:*insns* #:*frames* #:*stop-why* #:*ram-size* #:*rom-size* #:*entry*
    #:*unmapped* #:*hv-calls* #:*hash-every*
    #:+stop-none+ #:+stop-halt+ #:+stop-fault+
    #:+ram-max+ #:+rom-mem+ #:+rom-max+ #:+vram-mem+
    #:sun4u-clock-usec #:sun4u-size #:sun4u-show
    #:hv-reset #:hv-trap-p #:hv-handle-trap
    #:sun4u-dev-reset #:sun4u-tick #:sun4u-pil
    #:sun4u-phys-read #:sun4u-phys-write #:sun4u-bus-reset
    #:sun4u-load-image #:sun4u-load-rom #:sun4u-power-on #:sun4u-run-frame))

(in-package :sys.sun4u)

(define-model-family sun4u :role :machine)
