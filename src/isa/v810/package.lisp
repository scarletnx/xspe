;;;; package.lisp - the NEC V810 / VUE ISA package (src/isa/v810/README.md).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.v810
  (:use :cl :core)
  (:export #:v810 #:make-v810 #:v810-r #:v810-sr
           #:v810-pc #:v810-npc #:v810-exc #:v810-trap-vec
           #:+sr-eipc+ #:+sr-eipsw+ #:+sr-fepc+ #:+sr-fepsw+ #:+sr-ecr+
           #:+sr-psw+ #:+sr-pir+ #:+sr-tkcw+ #:+sr-chcw+ #:+sr-adtre+
           #:+psw-z+ #:+psw-s+ #:+psw-ov+ #:+psw-cy+ #:+psw-id+ #:+psw-ep+ #:+psw-np+
           #:+exc-none+ #:+exc-illegal+ #:+exc-trap+ #:+exc-divide-zero+ #:+exc-halt+
           #:v810-load #:v810-store #:v810-sr-read #:v810-sr-write
           #:v810-encodings #:v810-encoding #:v810-feature #:v810-len
           #:v810-execute #:v810-decode #:v810-fetch #:v810-reset-pc #:v810-step #:v810-run
           #:v810-emit16 #:v810-assemble #:v810-load-program
           #:v810-insn-cost #:v810-insn-cost-units))
