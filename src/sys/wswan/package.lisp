;;;; package.lisp - the SYS.WSWAN package: Bandai WonderSwan / Color / SwanCrystal.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.wswan
  (:use :cl :core :lib :isa.i386)
  (:export
    #:+cpu-hz+ #:+ws-w+ #:+ws-h+ #:+lines-per-frame+ #:+cycles-per-line+
    #:+iram+ #:+sram+ #:+sram-max+ #:+ieeprom+ #:+ceeprom+ #:+screen+ #:+rom+ #:+rom-max+
    #:*cpu* #:*cycles* #:*insns* #:*frames* #:*frame-limit* #:*insn-limit*
    #:*ws-stop* #:*frame-done* #:*hash-every* #:*scanline* #:*line-cyc*
    #:*ws-vertical* #:*rom-size* #:*rom-color* #:*rom-has-rtc* #:*sram-size*
    #:*audio-on* #:*audio-samples* #:*audio-nonzero*
    #:wswan-clock-usec #:wswan-size #:screen-pixel
    #:wswan-frame-hash #:wswan-show #:wswan-frame
    #:wswan-pad-set #:wswan-raise-irq
    #:wswan-phys-read #:wswan-phys-write #:wswan-port-read #:wswan-port-write
    #:ppu-reset #:ppu-render-line
    #:sound-reset #:sound-advance
    #:cart-reset #:cart-load #:cart-load-bytes
    #:wswan-power-on #:wswan-step #:wswan-run))
