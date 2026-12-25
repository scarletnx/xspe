;;;; package.lisp - the SYS.A5200 package: Atari 5200 SuperSystem.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.a5200
  (:use :cl :core :lib :isa.m6502 :dev.audio.pokey)
  (:export
    #:a5200hw
    #:*cpu* #:*cycles* #:*insns* #:*frames* #:*scanline*
    #:*frame-limit* #:*insn-limit* #:*a52-stop* #:*hash-every*
    #:*audio-on* #:*audio-samples* #:*audio-nonzero*
    #:*bios-size* #:*cart-size* #:*cart-kind* #:*cart-mapper*
    #:+ram+ #:+bios-rom+ #:+cart-rom+ #:+screen-w+ #:+screen-h+
    #:+cart-none+ #:+cart-32k+ #:+cart-16k-1c+ #:+cart-16k-2c+ #:+cart-bbsb+
    #:a52-clock-usec #:a52-size #:a52-ports #:screen-pixel #:a52-frame-hash #:a52-show
    #:a52-power-on #:a52-step #:a52-run #:a52-peek8 #:a52-read8 #:a52-write8
    #:a52-set-pot #:a52-set-keypad #:a52-set-fire #:a52-poll-pads
    #:gtia-color-rgb #:antic-render-frame
    #:cart-load #:cart-load-bytes #:bios-load #:bios-load-bytes))

(in-package :sys.a5200)

(define-model-family a5200hw :role :machine)
