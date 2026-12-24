;;;; package.lisp - the SYS.PCFX package: NEC V810, dual HuC6270 VDC, HuC6261 VCE, HuC6272 KING, ICU & Timer.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.pcfx
  (:use :cl :core :lib :isa.v810)
  (:export
    ;; CPU, clocks and backing windows (sched.lisp, loop.lisp)
    #:*cpu* #:*cycles* #:*insns* #:*frames* #:*scanline* #:*frame-limit* #:*insn-limit*
    #:*pcfx-stop* #:*frame-done* #:*entry-pc*
    #:+cpu-hz+ #:+screen-w+ #:+screen-h+
    #:+ram-base+ #:+ram-size+ #:+bios-base+ #:+bios-size+ #:+bram-base+ #:+bram-size+
    #:+vram0-base+ #:+satb0-base+ #:+vram1-base+ #:+satb1-base+ #:+kram-base+ #:+kram-size+
    #:+stage-base+
    #:pcfx-clock-usec #:pcfx-reset #:pcfx-power-on #:pcfx-step #:pcfx-run
    ;; Memory, I/O, ICU & Timer (mem.lisp)
    #:*icu-mask* #:*icu-prio0* #:*icu-prio1* #:*icu-pending*
    #:*timer-ctrl* #:*timer-period* #:*timer-counter* #:*bram-ctrl*
    #:*pad0-data* #:*pad1-data* #:*pcfx-unmapped*
    #:pcfx-peek8 #:pcfx-peek32 #:pcfx-load-rom-byte
    #:pcfx-update-irq #:pcfx-pending-irq-level #:pcfx-tick-cycles
    ;; Dual HuC6270 VDC, HuC6261 VCE, HuC6272 KING (vdc.lisp, present.lisp)
    #:*vdc-sr* #:*vdc-regs* #:*vdc-dmas* #:*vce-regs* #:*vce-pal* #:*king-regs*
    #:vram-r16 #:vram-w16 #:satb-r16 #:satb-w16 #:kram-r16 #:kram-w16
    #:vdc-read16 #:vdc-write16 #:vce-read16 #:vce-write16 #:king-read32 #:king-write32
    #:yuv844-to-rgb888 #:vce-scanline #:vce-line #:vce-pixel
    #:pcfx-size #:screen-pixel #:pcfx-frame-hash #:pcfx-show #:pcfx-frame #:*hash-every*
    ;; Loader (loader.lisp)
    #:pcfx-load-bytes #:pcfx-load-file))
