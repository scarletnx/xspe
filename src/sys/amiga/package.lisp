;;;; package.lisp - the SYS.AMIGA package: 68000, OCS Agnus/Denise/Paula, CIA-A/B and Hunk loader.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.amiga
  (:use :cl :core :lib :isa.m68k)
  (:export
    ;; CPU and clock (sched.lisp, loop.lisp)
    #:*cpu* #:*now* #:*insns* #:*frames* #:*scanline* #:*frame-limit* #:*insn-limit* #:*amiga-stop*
    #:+cpu-hz+ #:+screen-w+ #:+screen-h+
    #:amiga-clock-usec #:amiga-reset #:amiga-run
    ;; memory regions (sched.lisp, bus.lisp)
    #:+chip-ram+ #:+chip-size+ #:+slow-ram+ #:+slow-size+ #:+kick-rom+ #:+kick-size+ #:+screen+
    #:ami-read8 #:ami-read16 #:ami-read32 #:ami-write8 #:ami-write16 #:ami-write32
    #:ami-peek16 #:ami-peek32 #:*ami-unmapped*
    ;; CIA-A / CIA-B (cia.lisp)
    #:*ciaa-ovl* #:cia-read8 #:cia-write8
    ;; OCS custom chips (custom.lisp)
    #:*dmacon* #:*intena* #:*intreq* #:*blits-run* #:*cop-insns*
    #:custom-read16 #:custom-write16 #:paula-raise-irq
    ;; picture (present.lisp)
    #:amiga-size #:screen-pixel #:amiga-frame-hash #:amiga-show #:amiga-frame #:*hash-every*
    ;; loader (loader.lisp)
    #:*ami-entry* #:*ami-image-kind* #:*ami-hunks-loaded* #:*kick-loaded*
    #:amiga-load-bytes #:amiga-load-file #:amiga-load-kickstart #:amiga-boot))
