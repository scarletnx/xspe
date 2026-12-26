;;;; package.lisp - the ISA.CP1610 package: General Instrument CP1610 16-bit CPU.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.cp1610
  (:use :cl :core)
  (:export
    #:cp1610 #:make-cp1610 #:cp1610-p #:copy-cp1610
    #:cp1610-r #:cp1610-pc #:cp1610-npc #:cp1610-flags
    #:cp1610-halt #:cp1610-irq #:cp1610-irq-vec
    #:cp1610-cycles #:cp1610-exc #:cp1610-refused
    #:+flag-s+ #:+flag-z+ #:+flag-o+ #:+flag-c+
    #:+flag-i+ #:+flag-d+ #:+flag-intrm+
    #:+exc-none+ #:+exc-refused+
    ;; bus callbacks (bus.lisp), redefined by machines
    #:cp1610-read16 #:cp1610-write16 #:cp1610-bext
    ;; register helpers, decoder, executor & run loop (exec.lisp)
    #:cp1610-reg #:cp1610-set-reg
    #:cp1610-decode #:cp1610-execute
    #:cp1610-reset #:cp1610-step #:cp1610-run
    ;; compile-time assembler (asm.lisp)
    #:cp1610-assemble))
