;;;; package.lisp - the SPARC v7/v8/v9 ISA package (src/isa/sparc/README.md).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.sparc
  (:use :cl :core)
  (:export #:sparc #:make-sparc
           #:sparc-g #:sparc-w #:sparc-f
           #:sparc-y #:sparc-ccr #:sparc-asi #:sparc-fprs #:sparc-fsr #:sparc-tick
           #:sparc-cwp #:sparc-cansave #:sparc-canrestore #:sparc-cleanwin #:sparc-otherwin #:sparc-wstate
           #:sparc-psr #:sparc-wim #:sparc-tbr
           #:sparc-pstate #:sparc-tl #:sparc-pil #:sparc-tba #:sparc-tpc #:sparc-tnpc #:sparc-tstate #:sparc-tt
           #:sparc-ver
           #:sparc-pc #:sparc-npc #:sparc-nnpc #:sparc-jmp #:sparc-exc #:sparc-trap-num
           #:+sparc-nwin+
           #:+exc-none+ #:+exc-illegal+ #:+exc-privileged+ #:+exc-mem-not-aligned+
           #:+exc-tag-overflow+ #:+exc-divide-zero+ #:+exc-trap+
           #:+exc-window-overflow+ #:+exc-window-underflow+ #:+exc-fp-exception+
           #:sparc-rget #:sparc-rset #:sparc-fget-s #:sparc-fset-s #:sparc-fget-d #:sparc-fset-d
           #:sparc-load #:sparc-store #:sparc-asi-load #:sparc-asi-store
           #:sparc-encodings #:sparc-encoding #:sparc-feature
           #:sparc-execute #:sparc-decode #:sparc-fetch #:sparc-reset-pc #:sparc-step #:sparc-run
           #:sparc-emit32 #:sparc-assemble #:sparc-load-program
           #:sparc-insn-cost #:sparc-insn-cost-units))
