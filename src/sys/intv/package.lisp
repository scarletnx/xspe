;;;; package.lisp - the SYS.INTV package: Mattel Intellivision CP1610, STIC, AY-3-8914.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.intv
  (:use :cl :core :lib :isa.cp1610)
  (:export
    #:*cpu* #:*cycles* #:*insns* #:*frames* #:*intv-stop* #:*frame-limit* #:*insn-limit*
    #:*scanline* #:*cart-words* #:*exec-loaded* #:*grom-loaded* #:*ecs-loaded*
    #:*icart-active* #:*ivoice-en*
    #:+cart-mem+ #:+icart-mem+
    #:intv-clock-usec #:intv-power-on #:intv-step #:intv-run
    #:intv-peek16 #:intv-voice-enable
    #:intv-pad-set #:intv-disc-set #:intv-action-set #:intv-keypad-set
    #:ay14-reset #:ay14-read #:ay14-write #:ay14-set-ports #:ay14-sample
    #:*audio-on* #:*audio-samples* #:*audio-nonzero*
    #:stic-reset #:stic-read #:stic-write #:stic-render-frame #:stic-pixel
    #:*stic-disp-en* #:*stic-bus-open* #:*stic-fgbg* #:*stic-col*
    #:cart-load #:cart-load-bytes #:exec-load #:grom-load #:ecs-rom-load
    #:intv-size #:screen-pixel #:intv-frame-hash #:intv-show #:*hash-every*))
