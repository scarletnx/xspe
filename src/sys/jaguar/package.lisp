;;;; package.lisp - the SYS.JAGUAR package: MC68000, Tom (OP/Blitter/GPU), Jerry (PIT/Joypad/DSP).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.jaguar
  (:use :cl :core :lib :isa.m68k :isa.jagtom)
  (:export
    ;; CPU, clocks & memory layout (sched.lisp, loop.lisp)
    #:*cpu* #:*now* #:*insns* #:*frames* #:*scanline* #:*frame-limit* #:*insn-limit* #:*jag-stop*
    #:+cpu-hz+ #:+screen-w+ #:+screen-h+ #:+lines-per-frame+ #:+dram-base+ #:+dram-size+
    #:+cart-base+ #:+cart-size+ #:+boot-base+ #:+boot-size+ #:+tom-vector+
    #:jaguar-clock-usec #:jaguar-reset #:jaguar-boot #:jaguar-run
    ;; 24-bit bus (bus.lisp)
    #:jag-read8 #:jag-read16 #:jag-read32 #:jag-write8 #:jag-write16 #:jag-write32
    #:jag-peek16 #:jag-peek32 #:*jag-unmapped* #:*boot-loaded*
    ;; Tom (tom.lisp)
    #:*memcon1* #:*memcon2* #:*vmode* #:*bg* #:*bord1* #:*bord2* #:*vi* #:*vc*
    #:*int1-enable* #:*int1-pend* #:*olp* #:*pit0* #:*pit1*
    #:*op-objects* #:*blits-run* #:*vi-irqs* #:*jrisc-refusals*
    #:*gpu-ctrl* #:*gpu-pc* #:*gpu-sram*
    #:rgb16-to-rgb888 #:cry16-to-rgb888 #:tom-raise-irq #:tom-render-line
    #:tom-read16 #:tom-write16 #:tom-read32 #:tom-write32
    ;; Jerry (jerry.lisp)
    #:*jpit1* #:*jpit2* #:*j-int-enable* #:*j-int-pend* #:*joystick* #:*joybuts*
    #:*dsp-ctrl* #:*dsp-pc* #:*dsp-sram*
    #:jerry-read16 #:jerry-write16 #:jerry-read32 #:jerry-write32
    ;; picture (present.lisp)
    #:jaguar-size #:screen-pixel #:jaguar-frame-hash #:jaguar-show #:jaguar-frame #:*hash-every*
    ;; loader (loader.lisp)
    #:*jag-entry* #:*jag-image-kind*
    #:jaguar-load-bytes #:jaguar-load-file #:jaguar-load-bootrom))
