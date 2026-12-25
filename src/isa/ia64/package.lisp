;;;; package.lisp - the ISA.IA64 package: the Intel Itanium architecture (IA-64) at the application level; its state contract.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.ia64
  (:use :cl :core)
  (:export
    ;; the state (state.lisp)
    #:ia64 #:make-ia64 #:ia64-p #:copy-ia64
    #:ia64-gr #:ia64-nat #:ia64-fr #:ia64-pr #:ia64-br #:ia64-ar #:ia64-cfm #:ia64-psr
    #:ia64-ip #:ia64-npc #:ia64-ri #:ia64-taken #:ia64-lslot
    #:ia64-stk #:ia64-stk-nat #:ia64-bof #:ia64-ndirty
    #:ia64-alat-tag #:ia64-alat-addr #:ia64-alat-size #:ia64-alat-next
    #:ia64-exc #:ia64-ifa #:ia64-iim #:ia64-isr #:ia64-stop #:ia64-refused
    ;; the encodings (defia64.lisp, gen/opcodes.lisp)
    #:defia64enc #:defia64 #:ia64-encodings #:ia64-encoding
    ;; the guest role (frame.lisp, exec.lisp)
    #:ia64-execute #:ia64-decode #:ia64-step #:ia64-run #:ia64-start #:ia64-bundle-units
    #:ia64-frame-cfm #:ia64-bsp
    ;; the encoder (enc.lisp)
    #:ia64-slot #:ia64-bundle #:ia64-bundle-word
    ;; the floating-point register format (fp.lisp)
    #:+natval+ #:+fr-one+
    ;; cost models (cost.lisp)
    #:ia64-itanium1-gcc #:ia64-merced-gcc #:ia64-itanium2-gcc
    #:ia64-mckinley-gcc #:ia64-madison-gcc #:ia64-montecito-gcc
    #:ia64-tukwila-gcc #:ia64-poulson-gcc
    #:ia64-insn-cost #:ia64-insn-cost-units))
