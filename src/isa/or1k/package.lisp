;;;; package.lisp - the OpenRISC 1000 ISA package (src/isa/or1k/README.md).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.or1k
  (:use :cl :core)
  (:export #:or1k #:make-or1k #:or1k-r #:or1k-sr #:or1k-fpcsr
           #:or1k-maclo #:or1k-machi #:or1k-epcr #:or1k-esr #:or1k-eear #:or1k-ppc
           #:or1k-lr-valid #:or1k-lr-addr #:or1k-spr
           #:or1k-pc #:or1k-npc #:or1k-nnpc #:or1k-jmp #:or1k-exc #:or1k-trap-imm
           #:+exc-none+ #:+exc-illegal+ #:+exc-sys+ #:+exc-trap+ #:+exc-range+ #:+exc-cust+
           #:or1k-load #:or1k-store #:or1k-spr-read #:or1k-spr-write
           #:or1k-encodings #:or1k-encoding #:or1k-feature
           #:or1k-execute #:or1k-decode #:or1k-fetch #:or1k-reset-pc #:or1k-step #:or1k-run
           #:or1k-emit32 #:or1k-assemble #:or1k-load-program
           #:or1k-insn-cost #:or1k-insn-cost-units))
