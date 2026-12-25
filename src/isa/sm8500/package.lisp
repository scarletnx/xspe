;;;; package.lisp - the ISA.SM8500 package: Sharp SM8500 / SM8521 8-bit CPU.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.sm8500
  (:use :cl :core)
  (:export
    ;; state struct and accessors (state.lisp)
    #:sm8500 #:make-sm8500 #:sm8500-p #:copy-sm8500
    #:sm8500-pc #:sm8500-npc #:sm8500-sp
    #:sm8500-ps0 #:sm8500-ps1 #:sm8500-sys
    #:sm8500-ie0 #:sm8500-ie1 #:sm8500-ir0 #:sm8500-ir1
    #:sm8500-halt #:sm8500-dm #:sm8500-cycles #:sm8500-exc #:sm8500-refused
    ;; PS1 flag masks and status constants
    #:+flag-c+ #:+flag-z+ #:+flag-s+ #:+flag-v+
    #:+flag-d+ #:+flag-h+ #:+flag-b+ #:+flag-i+
    #:+halt-run+ #:+halt-halt+ #:+halt-stop+
    #:+vec-reset+ #:+exc-refused+
    ;; models (model.lisp)
    #:sm8500-models #:sm8500-model-isa #:sm8500-model-prop #:with-sm8500-model
    ;; bus hooks (bus.lisp), redefined by the machine
    #:sm8500-bus-read8 #:sm8500-bus-write8
    #:sm8500-bus-dm-read8 #:sm8500-bus-dm-write8
    ;; working register helpers (alu.lisp)
    #:sm8500-wreg-addr #:sm8500-rd8 #:sm8500-wr8 #:sm8500-rd16 #:sm8500-wr16
    #:sm8500-get-r #:sm8500-set-r #:sm8500-get-rr #:sm8500-set-rr
    ;; system & interrupt helpers (sys.lisp)
    #:sm8500-raise-irq #:sm8500-clear-irq #:sm8500-check-irqs
    ;; execution & assembler (exec.lisp, asm.lisp)
    #:sm8500-decode #:sm8500-execute
    #:sm8500-reset #:sm8500-step #:sm8500-run #:sm8500-step-dt
    #:sm8500-report-stop #:sm8500-step-or-fault
    #:sm8500-assemble))
