;;;; package.lisp - the SYS.LYNX package: Atari Lynx / Lynx II handheld console.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.lynx
  (:use :cl :core :lib :isa.m6502)
  (:export
    #:+cpu-hz+ #:+screen-w+ #:+screen-h+ #:+frame-cycles+
    #:+ram+ #:+bootrom+ #:+screen+ #:+cart0+ #:+cart1+ #:+cart-max+
    #:*cpu* #:*cycles* #:*insns* #:*frames* #:*frame-limit* #:*insn-limit*
    #:*lynx-stop* #:*frame-done* #:*hash-every* #:*mapctl*
    #:*cart0-size* #:*cart1-size* #:*cart0-page* #:*cart1-page*
    #:*bootrom-loaded* #:*bll-loaded* #:*bll-entry* #:*cart-rot*
    #:*audio-on* #:*audio-samples* #:*audio-nonzero*
    #:lynx-clock-usec #:lynx-size #:screen-pixel
    #:lynx-frame-hash #:lynx-show #:lynx-frame
    #:lynx-pad-set #:lynx-read8 #:lynx-write8 #:lynx-peek8
    #:suzy-reset #:suzy-read8 #:suzy-write8 #:suzy-run-scb-chain
    #:mikey-reset #:mikey-read8 #:mikey-write8 #:mikey-tick-cycle #:mikey-render-frame
    #:cart-load #:bios-load
    #:lynx-power-on #:lynx-step #:lynx-run))
