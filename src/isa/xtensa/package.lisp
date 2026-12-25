;;;; package.lisp - the ISA.XTENSA package: the Xtensa ISA (core and options) for one configuration; its state contract.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.xtensa
  (:use :cl :core)
  (:export
    ;; the ISA and its model (model/*.lisp, state.lisp)
    #:xtensa #:xt-model-has #:xt-model-value
    ;; the state (state.lisp)
    #:make-xtensa #:xtensa-p #:copy-xtensa
    #:xtensa-ar #:xtensa-phys #:xtensa-pc #:xtensa-npc #:xtensa-taken
    #:xtensa-sar #:xtensa-lbeg #:xtensa-lend #:xtensa-lcount #:xtensa-br
    #:xtensa-scompare1 #:xtensa-acclo #:xtensa-acchi #:xtensa-m
    #:xtensa-windowbase #:xtensa-windowstart #:xtensa-ps
    #:xtensa-epc #:xtensa-eps #:xtensa-excsave #:xtensa-depc #:xtensa-exccause #:xtensa-excvaddr
    #:xtensa-vecbase #:xtensa-interrupt #:xtensa-intenable #:xtensa-misc
    #:xtensa-cpenable #:xtensa-fr #:xtensa-fcr #:xtensa-fsr
    #:xtensa-exc #:xtensa-faddr #:xtensa-stop #:xtensa-refused
    ;; the encodings and the semantics (defxt.lisp)
    #:defxt #:xt-encoding
    ;; the guest role (exec.lisp, asm.lisp)
    #:xtensa-execute #:xtensa-decode #:xtensa-step #:xtensa-run #:xtensa-start #:xtensa-reset
    #:xtensa-fetch #:xtensa-insn-length #:xtensa-rotate #:xtensa-assemble #:xtensa-labels
    ;; cost models (cost.lisp)
    #:xtensa-lx6-gcc #:xtensa-lx7-gcc #:xtensa-call0-gcc #:xtensa-windowed-gcc
    #:xtensa-insn-cost #:xtensa-insn-cost-units))
