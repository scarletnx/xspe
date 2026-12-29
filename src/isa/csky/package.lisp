;;;; package.lisp - package ISA.CSKY for the C-SKY ABIv1 and ABIv2 processor family.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.csky
  (:use :cl :core)
  (:export
   ;; models & state
   #:csky-cpu #:make-csky-cpu #:csky-models #:csky-model-isa #:csky-sym
   #:csky-r #:csky-cr #:csky-fr #:csky-hi #:csky-lo
   #:csky-hi-guard #:csky-lo-guard #:csky-v #:csky-sce #:csky-sce-bk
   #:csky-pc #:csky-npc #:csky-mem #:csky-mem-size
   #:csky-exc #:csky-stop #:csky-refused #:csky-ex-valid #:csky-ex-addr
   #:csky-irq #:csky-ivec
   #:csky-psr #:csky-vbr #:csky-epsr #:csky-fpsr #:csky-epc #:csky-fpc
   #:csky-c-bit
   ;; exceptions & refusal
   #:+exc-reset+ #:+exc-misaligned+ #:+exc-access+ #:+exc-div-zero+
   #:+exc-illegal+ #:+exc-priv+ #:+exc-bkpt+ #:+exc-trap0+ #:+exc-trap1+
   #:+exc-trap2+ #:+exc-trap3+ #:+exc-irq+ #:+exc-refused+
   #:+exc-float+ #:+refused-undescribed+ #:+refused-coprocessor+ #:+refused-unsourced+ #:+refused-trust+
   ;; models
   #:ck610 #:ck801 #:ck802 #:ck803 #:ck807 #:ck810 #:ck860
   #:ck610-step #:ck610-run #:ck610-reset #:ck610-start #:ck610-decode #:ck610-execute
   #:ck801-step #:ck801-run #:ck801-reset #:ck801-start #:ck801-decode #:ck801-execute
   #:ck802-step #:ck802-run #:ck802-reset #:ck802-start #:ck802-decode #:ck802-execute
   #:ck803-step #:ck803-run #:ck803-reset #:ck803-start #:ck803-decode #:ck803-execute
   #:ck807-step #:ck807-run #:ck807-reset #:ck807-start #:ck807-decode #:ck807-execute
   #:ck810-step #:ck810-run #:ck810-reset #:ck810-start #:ck810-decode #:ck810-execute
   #:ck860-step #:ck860-run #:ck860-reset #:ck860-start #:ck860-decode #:ck860-execute
   ;; encoding & assembly helpers
   #:csky-encodings #:csky-encode #:csky-asm-word #:csky-asm-hword
   #:csky-load-program #:csky-mem-r8 #:csky-mem-r16 #:csky-mem-r32
   #:csky-mem-w8 #:csky-mem-w16 #:csky-mem-w32
   ;; cost model
   #:csky-gcc #:ck801-gcc #:ck802-gcc #:ck803-gcc #:ck807-gcc #:ck810-gcc #:ck860-gcc
   #:csky-insn-cost #:csky-insn-cost-units))
