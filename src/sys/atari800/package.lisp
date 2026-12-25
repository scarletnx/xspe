;;;; package.lisp - the SYS.ATARI800 package: Atari 800 home computer.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.atari800
  (:use :cl :core :lib :isa.m6502 :dev.audio.pokey :dev.io.m6821)
  (:export
    #:atari800hw
    #:*cpu* #:*pia*
    #:*cycles* #:*insns* #:*frames* #:*scanline*
    #:*frame-limit* #:*insn-limit* #:*a8-stop* #:*hash-every*
    #:*audio-on* #:*audio-samples* #:*audio-nonzero*
    #:*entry-addr* #:*os-size* #:*cart-size*
    #:*wsync* #:*antic-any-ext*
    #:+ram+ #:+os-rom+ #:+cart-rom+ #:+screen-w+ #:+screen-h+
    #:a8-clock-usec #:a8-size #:a8-pal-p #:a8-lines-per-frame #:a8-cpu-hz
    #:screen-pixel #:a8-frame-hash #:a8-show
    #:a8-power-on #:a8-step #:a8-run #:a8-peek8 #:a8-read8 #:a8-write8 #:a8-update-irq
    #:gtia-color-rgb #:gtia-read #:gtia-write #:gtia-set-trig
    #:antic-read #:antic-write #:antic-frame-start #:antic-step-scanline #:antic-render-frame
    #:xex-load #:xex-load-bytes #:os-load #:os-load-bytes))

(in-package :sys.atari800)

(define-model-family atari800hw :role :machine)
