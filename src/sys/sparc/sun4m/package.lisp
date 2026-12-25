;;;; package.lisp - the SYS.SUN4M package: Sun SPARC sun4m workstations/servers and GRLIB LEON3.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.sun4m
  (:use :cl :core :lib :dev :isa.sparc :dev.io.z8530 :dev.storage.blk :dev.storage.scsi :dev.video.fb)
  (:export
    #:*cpu* #:*ticks* #:*insns* #:*frames* #:*stop-why* #:*ram-size* #:*rom-size* #:*entry*
    #:*unmapped* #:*hash-every*
    #:+stop-none+ #:+stop-halt+ #:+stop-fault+
    #:+ram-max+ #:+rom-mem+ #:+rom-max+ #:+vram-mem+ #:+vram-max+
    #:sun4m-clock-usec #:sun4m-size #:sun4m-pixel #:sun4m-show
    #:slavio-reset #:slavio-tick #:slavio-pil
    #:grlib-reset #:grlib-tick #:grlib-pil
    #:sun4m-phys-read #:sun4m-phys-write #:sun4m-bus-reset
    #:sun4m-load-image #:sun4m-load-rom #:sun4m-power-on #:sun4m-run-frame))

(in-package :sys.sun4m)

(define-model-family sun4m :role :machine)
