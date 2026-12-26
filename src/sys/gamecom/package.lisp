;;;; package.lisp - the SYS.GAMECOM package: Tiger Game.com handheld console.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.gamecom
  (:use :cl :core :lib :isa.sm8500)
  (:export
    #:+cpu-hz+ #:+screen-w+ #:+screen-h+ #:+frame-cycles+
    #:+iram+ #:+wram+ #:+vram0+ #:+vram1+ #:+irom+ #:+slot0+ #:+slot1+ #:+cart-max+ #:+screen+
    #:*cpu* #:*cycles* #:*insns* #:*frames* #:*frame-limit* #:*insn-limit*
    #:*gc-stop* #:*frame-done* #:*hash-every*
    #:*irom-loaded* #:*slot0-size* #:*slot1-size* #:*active-slot*
    #:*audio-on* #:*audio-samples* #:*audio-nonzero*
    #:gamecom-clock-usec #:gamecom-size #:screen-pixel
    #:gamecom-frame-hash #:gamecom-show #:gamecom-frame
    #:gamecom-pad-set #:gamecom-touch-set
    #:gamecom-read8 #:gamecom-write8 #:gamecom-peek8
    #:lcd-reset #:lcd-render-frame #:dma-execute
    #:sound-reset #:sound-advance
    #:cart-load-slot0 #:cart-load-slot1 #:irom-load
    #:gamecom-power-on #:gamecom-step #:gamecom-run))
