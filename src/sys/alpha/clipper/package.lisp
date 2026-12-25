;;;; package.lisp - the SYS.CLIPPER package: DEC/Compaq Alpha Clipper (21272 Tsunami/Typhoon).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.clipper
  (:use :cl :core :lib :isa.alpha :dev :dev.bus.pci :dev.irq.i8259
        :dev.timer.i8254 :dev.timer.rtc :dev.io.uart)
  (:export
    ;; models
    #:clipper
    ;; params.lisp
    #:+cpu-hz+ #:+ram-max-mib+ #:*cpu* #:*ticks* #:*insns*
    #:*opt-bios* #:*opt-mem* #:*opt-hd* #:*opt-hd-rw* #:*opt-cdrom* #:*opt-vgabios* #:*opt-board*
    ;; board.lisp
    #:clipper-phys-read #:clipper-phys-write #:clipper-reset #:clipper-isa-irq
    #:*ram-size* #:*pal-loaded* #:*entry-pc* #:*palbr*
    ;; cpu.lisp
    #:+cpu-go+ #:+cpu-stop+ #:+cpu-halt+ #:cpu-run #:say-cpu #:*intrs*
    ;; isa.lisp & simhdev.lisp
    #:clipper-picture-size #:clipper-show
    #:*deqna* #:*mscp* #:clipper-simh-reset #:clipper-simh-tick))

(in-package :sys.clipper)

(define-model-family clipper :role :machine)
