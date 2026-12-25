;;;; package.lisp - the ISA.HPPA package: the PA-RISC 1.1 and 2.0 family on one description.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.hppa
  (:use :cl :core)
  (:export
    ;; CPU models (model.lisp, model/*.lisp)
    #:hppa-models #:hppa-model-isa #:with-hppa-model
    #:hppa32 #:hppa64
    ;; the state (state.lisp): one struct for every model
    #:hppa #:make-hppa #:hppa-p #:copy-hppa
    #:hppa-gr #:hppa-fr #:hppa-sr #:hppa-cr #:hppa-shadow
    #:hppa-iaoq-f #:hppa-iaoq-b #:hppa-iaoq-n
    #:hppa-iasq-f #:hppa-iasq-b #:hppa-iasq-n
    #:hppa-psw #:hppa-cb #:hppa-branch-taken
    #:hppa-exc #:hppa-faddr #:hppa-stop #:hppa-refused
    ;; PSW / CR constants (state.lisp)
    #:+psw-i+ #:+psw-d+ #:+psw-p+ #:+psw-q+ #:+psw-r+ #:+psw-f+ #:+psw-g+ #:+psw-o+
    #:+psw-m+ #:+psw-v+ #:+psw-c+ #:+psw-b+ #:+psw-x+ #:+psw-n+ #:+psw-e+ #:+psw-w+
    #:+cr-sar+ #:+cr-iva+ #:+cr-it+ #:+cr-iiasq+ #:+cr-iiaoq+ #:+cr-iir+
    #:+cr-isr+ #:+cr-ior+ #:+cr-ipsw+
    #:+exc-ill+ #:+exc-break+ #:+exc-priv-opr+ #:+exc-priv-reg+
    #:+exc-overflow+ #:+exc-cond+ #:+exc-assist+ #:+exc-unalign+
    ;; the encodings (defhppa.lisp, gen/opcodes.lisp)
    #:defhppaenc #:defhppa #:hppa-encoding #:hppa-encodings
    ;; the guest role (exec.lisp, asm.lisp)
    #:hppa-assemble
    ;; the host role (enc.lisp, cost.lisp)
    #:hppa-encoder-name #:hppa-emit32
    #:hppa-pa7000-gcc #:hppa-pa7100-gcc #:hppa-pa7100lc-gcc #:hppa-pa7200-gcc
    #:hppa-pa7300lc-gcc #:hppa-pa8000-gcc #:hppa-pa8200-gcc #:hppa-pa8500-gcc
    #:hppa-insn-cost #:hppa-insn-cost-units))
