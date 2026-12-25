;;;; package.lisp - the ISA.RX package: the Renesas RX family (RXv1, RXv2, RXv3) on one description.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.rx
  (:use :cl :core)
  (:export
    ;; CPU models (model.lisp, model/*.lisp)
    #:rx-models #:rx-model-isa #:with-rx-model
    #:rxv1 #:rxv2 #:rxv3
    ;; the state (state.lisp)
    #:rx #:make-rx #:rx-p #:copy-rx
    #:rx-r #:rx-pc #:rx-npc #:rx-psw #:rx-fpsw
    #:rx-isp #:rx-usp #:rx-bpsw #:rx-bpc #:rx-fintv #:rx-intb #:rx-extb
    #:rx-acc #:rx-acc1 #:rx-dr #:rx-dpsw
    #:rx-exc #:rx-trap-vec #:rx-faddr #:rx-stop #:rx-refused
    ;; PSW & exception constants
    #:+psw-c+ #:+psw-z+ #:+psw-s+ #:+psw-o+ #:+psw-i+ #:+psw-u+ #:+psw-pm+
    #:+exc-priv+ #:+exc-access+ #:+exc-ill+ #:+exc-fpu+ #:+exc-brk+ #:+exc-int+
    ;; encodings (defrx.lisp, gen/opcodes.lisp)
    #:defrxenc #:defrx #:rx-encoding #:rx-encodings
    ;; guest & host helpers (exec.lisp, asm.lisp, enc.lisp, cost.lisp)
    #:rx-assemble #:rx-encoder-name #:rx-emit-bytes
    #:rx-gcc #:rx100-gcc #:rx200-gcc #:rx600-gcc #:rx610-gcc
    #:rxv2-gcc #:rxv3-gcc #:rxv3-dfpu-gcc
    #:rx-insn-cost #:rx-insn-cost-units))
