;;;; package.lisp - the SYS.COLECO package: ColecoVision Z80, TMS9918A, SN76489, SGM AY-3-8910.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.coleco
  (:use :cl :core :lib :isa.z80 :dev.video.tms9918 :dev.audio.sn76489 :dev.audio.ay8910)
  (:export
    #:*cpu* #:*cycles* #:*insns* #:*frames* #:*coleco-stop* #:*frame-limit* #:*insn-limit*
    #:*scanline* #:*cart-entry* #:*cart-size* #:*bios-size* #:*ctrl-mode*
    #:*sgm-present* #:*sgm-ram-en* #:*sgm-bios-off*
    #:*mega-mode* #:*mega-bank* #:*mega-banks*
    #:+ram+ #:+bios+ #:+sgm-ram+ #:+cart+
    #:coleco-cpu-hz #:coleco-cycles-per-line #:coleco-lines-per-frame #:coleco-vblank-line
    #:coleco-clock-usec #:coleco-power-on #:coleco-step #:coleco-run
    #:coleco-peek8 #:coleco-sgm-enable
    #:coleco-pad-set #:coleco-keypad-set #:coleco-sac-set #:coleco-spinner-move
    #:*audio-on* #:*audio-samples* #:*audio-nonzero*
    #:cart-load #:cart-load-bytes #:bios-load
    #:coleco-size #:screen-pixel #:coleco-frame-hash #:coleco-show #:*hash-every*))
