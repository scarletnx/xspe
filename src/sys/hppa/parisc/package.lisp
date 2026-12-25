;;;; package.lisp - the SYS.PARISC package: HP PA-RISC B160L (PA-1.1) and C3700 (PA-2.0) boards.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.parisc
  (:use :cl :core :lib :isa.hppa :dev :dev.bus.pci :dev.irq.i8259 :dev.io.uart)
  (:export
    ;; models
    #:parisc #:b160l #:c3700
    ;; params.lisp
    #:+cpu-hz+ #:+ram-max-mib+ #:*cpu* #:*ticks* #:*insns*
    #:*opt-bios* #:*opt-mem* #:*opt-vgabios* #:*opt-board*
    ;; board.lisp
    #:parisc-phys-read #:parisc-phys-write #:parisc-reset
    #:*ram-size* #:*fw-base* #:*fw-size* #:*entry-pc*
    #:parisc-picture-size #:parisc-pixel #:parisc-show
    ;; cpu.lisp
    #:+cpu-go+ #:+cpu-stop+ #:+cpu-halt+ #:cpu-run #:say-cpu #:*intrs*))

(in-package :sys.parisc)

(define-model-family parisc :role :machine)
