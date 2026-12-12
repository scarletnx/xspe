;;;; package.lisp - the MicroBlaze ISA package (src/isa/microblaze/README.md).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.microblaze
  (:use :cl :core)
  (:export #:microblaze #:make-microblaze #:mb-r #:mb-msr #:mb-ear #:mb-esr
           #:mb-fsr #:mb-btr #:mb-edr #:mb-imm-valid #:mb-imm-val
           #:mb-lr-valid #:mb-lr-addr #:mb-fsl #:mb-spr
           #:mb-pc #:mb-npc #:mb-nnpc #:mb-jmp #:mb-exc
           #:+exc-none+ #:+exc-illegal+ #:+exc-divzero+ #:+exc-fpu+ #:+exc-brk+
           #:mb-load #:mb-store #:mb-spr-read #:mb-spr-write
           #:mb-encodings #:mb-encoding #:mb-feature
           #:mb-execute #:mb-decode #:mb-fetch #:mb-reset-pc #:mb-step #:mb-run
           #:mb-emit32 #:mb-assemble #:mb-load-program
           #:mb-insn-cost #:mb-insn-cost-units))
