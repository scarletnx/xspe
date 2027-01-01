;;;; package.lisp - the SYS.CDC48 package: multi-model CDC 1604 and 3000 series mainframe.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Model facts (core size, word width, banked/paged features, card reader, instruction timing)
;;;; live in src/sys/cdc48/model/*.lisp (family CDC48HW) and resolve via src/sys/cdc48/model.lisp.

(defpackage :sys.cdc48
  (:use :cl :core :lib :isa.cdc48)
  (:export
    #:cdc48hw #:m1604 #:m3300 #:m3600
    #:cdc48-word-bits #:cdc48-mwords #:cdc48-octal-digits #:cdc48-origins-p
    #:cdc48-usec #:cdc48-cards-p #:cdc48-banked-p #:cdc48-paged-p #:cdc48-shown-b
    #:cdc48-write-model-name #:cdc48-start-cpu #:cdc48-step-cpu
    ;; the processor, core and the run (io.lisp, loop.lisp)
    #:*cpu* #:*insns* #:*slices* #:*loaded* #:*insn-limit* #:*slice-limit* #:*stop* #:*slice-done*
    #:+buffer+ #:core-word #:core-set-word #:clear-core #:power-on #:cpu-step #:cpu-run
    ;; the console, the paper tape, the cards and the channels (io.lisp, simhdev.lisp)
    #:*selected-equip* #:*tty-host-echo* #:*tty-out* #:*tty-out-len* #:tty-reset #:bcd-to-ascii
    #:*pt-in-buf* #:*pt-in-pos* #:*pt-in-len* #:*pt-out-buf* #:*pt-out-len* #:pt-load-bytes #:card-load-bytes
    #:*chan-active* #:*chan-done* #:*chan-int-mask* #:io-reset #:tick-channels
    #:*cdc48-chan* #:*cdc48-6681* #:*cdc48-con* #:*cdc48-tty*
    #:cdc48-simh-reset #:cdc48-simh-tick #:cdc48-simh-read #:cdc48-simh-write #:cdc48-simh-irq-p
    ;; the core image (loader.lisp)
    #:load-octal-bytes))

(in-package :sys.cdc48)

(define-model-family cdc48hw :role :machine)
