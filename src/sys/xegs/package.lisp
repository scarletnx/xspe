;;;; package.lisp - the SYS.XEGS package: Atari XE Game System (XEGS).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.xegs
  (:use :cl :core :lib :isa.m6502 :dev.audio.pokey :dev.io.m6821)
  (:export
    #:xegshw
    #:*cpu* #:*pia*
    #:*cycles* #:*insns* #:*frames* #:*scanline*
    #:*frame-limit* #:*insn-limit* #:*xegs-stop* #:*hash-every*
    #:*audio-on* #:*audio-samples* #:*audio-nonzero*
    #:*entry-addr* #:*sysrom-size* #:*cart-size* #:*cart-kind* #:*cart-mapper*
    #:*cart-bank* #:*cart-on* #:*keyboard-attached*
    #:+ram+ #:+sys-rom+ #:+cart-rom+ #:+screen-w+ #:+screen-h+
    #:+cart-none+ #:+cart-8k+ #:+cart-16k+ #:+cart-xegs+ #:+cart-swxegs+
    #:xegs-clock-usec #:xegs-size #:xegs-pal-p #:xegs-lines-per-frame #:xegs-cpu-hz
    #:screen-pixel #:xegs-frame-hash #:xegs-show
    #:xegs-power-on #:xegs-step #:xegs-run #:xegs-peek8 #:xegs-read8 #:xegs-write8
    #:gtia-color-rgb #:antic-render-frame
    #:xegs-load #:xegs-load-bytes #:sysrom-load #:sysrom-load-bytes))

(in-package :sys.xegs)

(define-model-family xegshw :role :machine)
