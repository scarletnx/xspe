;;;; package.lisp - the ARC ISA package (src/isa/arc/README.md).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.arc
  (:use :cl :core)
  (:export #:arc #:make-arc #:arc-gpr #:arc-status #:arc-pc #:arc-npc #:arc-exc
           #:arc-aux #:arc-limm0 #:arc-limm1
           #:arc-dly #:arc-dtarget #:arc-dtaken #:arc-dcall #:arc-indelay
           #:arc-lp-start #:arc-lp-end #:arc-res-addr #:arc-res-ok
           #:arc-eret #:arc-erstatus #:arc-ecr #:arc-efa
           #:+exc-none+ #:+exc-illegal+ #:+exc-div0+ #:+exc-break+
           #:+exc-swi+ #:+exc-trap+ #:+exc-sleep+ #:+exc-align+ #:+exc-aux+
           #:arc-encodings #:arc-meta
           #:arc32-execute #:arc16-execute #:arc32-decode #:arc16-decode
           #:arc-step #:arc-run #:arc-asm #:arc-load-program
           #:arc-insn-cost #:arc-insn-cost-units))
