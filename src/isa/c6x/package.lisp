;;;; package.lisp - package ISA.C6X for the TI TMS320C6000 (C62x/C64x/C64x+/C67x/C674x) DSP family.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.c6x
  (:use :cl :core)
  (:export
   ;; models & state
   #:c6x-cpu #:make-c6x-cpu #:c6x-models #:c6x-model-isa #:c6x-sym
   #:c6x-a #:c6x-b #:c6x-cr #:c6x-pc #:c6x-npc #:c6x-mem #:c6x-mem-size
   #:c6x-exc #:c6x-stop #:c6x-refused #:c6x-ll-valid #:c6x-ll-addr
   #:+cr-amr+ #:+cr-csr+ #:+cr-ifr+ #:+cr-icr+ #:+cr-ier+ #:+cr-istp+
   #:+cr-irp+ #:+cr-nrp+ #:+cr-tscl+ #:+cr-tsch+ #:+cr-ilc+ #:+cr-rilc+
   #:+cr-rep+ #:+cr-fadcr+ #:+cr-faucr+ #:+cr-fmcr+ #:+cr-gfpgfr+ #:+cr-tsr+
   #:+cr-ssr+ #:+cr-gplya+ #:+cr-gplyb+
   #:+exc-illegal+ #:+exc-misaligned+ #:+exc-swe+ #:+exc-swenr+ #:+exc-refused+
   #:+refused-undescribed+ #:+refused-gf-size+
   ;; models
   #:c62x #:c64x #:c64xp #:c67x #:c674x
   #:c62x-step #:c62x-run #:c62x-reset #:c62x-start #:c62x-decode #:c62x-execute
   #:c64x-step #:c64x-run #:c64x-reset #:c64x-start #:c64x-decode #:c64x-execute
   #:c64xp-step #:c64xp-run #:c64xp-reset #:c64xp-start #:c64xp-decode #:c64xp-execute
   #:c67x-step #:c67x-run #:c67x-reset #:c67x-start #:c67x-decode #:c67x-execute
   #:c674x-step #:c674x-run #:c674x-reset #:c674x-start #:c674x-decode #:c674x-execute
   ;; encoding & memory helpers
   #:c6x-encodings #:c6x-encode #:c6x-decode-name #:c6x-load-program
   #:c6x-mem-r8 #:c6x-mem-r16 #:c6x-mem-r32 #:c6x-mem-w8 #:c6x-mem-w16 #:c6x-mem-w32
   ;; cost models
   #:c62x-gcc #:c64x-gcc #:c64xp-gcc #:c67x-gcc #:c67xp-gcc #:c674x-gcc
   #:c6x-insn-cost #:c6x-insn-cost-units))
