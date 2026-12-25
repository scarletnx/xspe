;;;; package.lisp - the NEC V810 / VUE ISA package (src/isa/v810/README.md).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.v810
  (:use :cl :core)
  (:export #:v810 #:make-v810 #:v810-r #:v810-sr
           #:v810-pc #:v810-npc #:v810-exc #:v810-trap-vec
           #:+sr-eipc+ #:+sr-eipsw+ #:+sr-fepc+ #:+sr-fepsw+ #:+sr-ecr+
           #:+sr-psw+ #:+sr-pir+ #:+sr-tkcw+ #:+sr-chcw+ #:+sr-adtre+
           #:+psw-z+ #:+psw-s+ #:+psw-ov+ #:+psw-cy+ #:+psw-id+ #:+psw-ep+ #:+psw-np+ #:+psw-imask+
           #:+exc-none+ #:+exc-illegal+ #:+exc-trap+ #:+exc-divide-zero+ #:+exc-halt+
           #:v810-load #:v810-store #:v810-io-load #:v810-io-store
           #:v810-bus-read8 #:v810-bus-read16 #:v810-bus-read32
           #:v810-bus-write8 #:v810-bus-write16 #:v810-bus-write32
           #:v810-io-read8 #:v810-io-read16 #:v810-io-read32
           #:v810-io-write8 #:v810-io-write16 #:v810-io-write32
           #:v810-sr-read #:v810-sr-write #:v810-psw
           #:v810-encodings #:v810-encoding #:v810-feature #:v810-len
           #:v810-execute #:v810-decode #:v810-fetch #:v810-reset-pc #:v810-interrupt #:v810-step #:v810-run
           #:v810-emit16 #:v810-assemble #:v810-load-program
           #:v850-gcc #:v810-gcc #:v850e-gcc #:v850e1-gcc
           #:v850e2-gcc #:v850e2v3-gcc #:v850e3v5-gcc
           #:v810-insn-cost #:v810-insn-cost-units))
