;;;; package.lisp - the SYS.MAC package: 68k Macintosh family (128K..Quadra 800..PowerBook 540).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.mac
  (:use :cl :core :lib :isa.m68k)
  (:export
    ;; Machine model family (model/*.lisp)
    #:mac
    ;; CPU, clocks and run state (sched.lisp, loop.lisp)
    #:*cpu* #:*cycles* #:*insns* #:*frames* #:*q8-stop* #:*frame-limit* #:*insn-limit*
    #:*scanline* #:*ram-size* #:*rom-size* #:*rom-overlay* #:*entry*
    #:q8-clock-usec #:q8-power-on #:q8-step #:q8-run #:q8-cycles
    ;; memory regions (sched.lisp)
    #:+ram+ #:+ram-max+ #:+rom+ #:+rom-max+ #:+vram+ #:+vram-size+ #:+screen+ #:+load-base+
    ;; DAFB, VIA1/VIA2, LLE peripherals and bus (dafb.lisp, via.lisp, mem.lisp, ...)
    #:*dafb-base* #:*dafb-stride* #:*dafb-depth* #:*dafb-ctrl* #:*dafb-irq* #:*dafb-sense*
    #:dafb-read32 #:dafb-write32 #:dafb-render-frame #:dafb-rgb555
    #:via-read8 #:via-write8 #:via-tick #:via-raise-ifr
    #:djmemc-read32 #:djmemc-write32 #:asc-read8 #:asc-write8
    #:esp-read8 #:esp-write8 #:esp-pdma-read #:esp-pdma-write
    #:sonic-read32 #:sonic-write32 #:sonic-prom-read8
    #:scc-read8 #:scc-write8 #:swim-read8 #:swim-write8
    #:q8-read8 #:q8-read16 #:q8-read32 #:q8-write8 #:q8-write16 #:q8-write32
    #:q8-peek8 #:q8-peek16 #:q8-peek32
    ;; loaders (loader.lisp)
    #:image-load #:image-load-bytes #:rom-load #:rom-load-bytes
    ;; picture (present.lisp)
    #:q8-size #:screen-pixel #:q8-frame-hash #:q8-show #:*hash-every*))

(in-package :sys.mac)

(define-model-family mac :role :machine)
