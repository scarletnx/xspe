;;;; package.lisp - the SYS.A7800 package: Atari 7800 ProSystem.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.a7800
  (:use :cl :core :lib :isa.m6502 :dev.audio.tiasound :dev.audio.pokey :dev.video.maria)
  (:export
    #:a7800hw
    #:*cpu* #:*master-cycles* #:*cycles* #:*insns* #:*frames* #:*scanline*
    #:*frame-limit* #:*insn-limit* #:*a78-stop* #:*hash-every*
    #:*audio-on* #:*audio-samples* #:*audio-nonzero*
    #:*bios-size* #:*cart-size* #:*cart-type* #:*cart-bank* #:*cart-pokey-4000* #:*cart-pokey-0450*
    #:+ram+ #:+bios-rom+ #:+cart-ram+ #:+cart-rom+ #:+screen-w+ #:+screen-h+
    #:a78-clock-usec #:a78-size #:a78-pal-p #:a78-lines-per-frame #:a78-master-hz
    #:screen-pixel #:a78-frame-hash #:a78-show
    #:a78-power-on #:a78-step #:a78-run #:a78-peek8 #:a78-read8 #:a78-write8
    #:a78-poll-pads #:cart-load #:cart-load-bytes #:bios-load #:bios-load-bytes))

(in-package :sys.a7800)

(define-model-family a7800hw :role :machine)
