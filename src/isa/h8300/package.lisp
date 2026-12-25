;;;; package.lisp - the ISA.H8300 package: the Hitachi/Renesas H8/300 family on one description.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.h8300
  (:use :cl :core)
  (:export
    ;; CPU models (model.lisp, model/*.lisp)
    #:h8300-models #:h8300-model-isa #:with-h8300-model
    #:h8300 #:h8300h #:h8s #:h8sx
    ;; the state (state.lisp): one struct for every model
    #:h8-cpu #:make-h8-cpu #:h8-cpu-p #:copy-h8-cpu
    #:h8-er #:h8-ccr #:h8-exr #:h8-mach #:h8-macl #:h8-vbr #:h8-sbr
    #:h8-pc #:h8-npc #:h8-exc #:h8-stop #:h8-refused #:h8-irq #:h8-ivec
    ;; encodings (defh8.lisp, gen/opcodes.lisp)
    #:defh8enc #:defh8 #:h8300-encoding #:h8300-encodings #:h8300-encoding-entry
    ;; guest role (exec.lisp, exc.lisp, asm.lisp)
    #:h8300-assemble
    ;; encoders (enc.lisp) and cost model (cost.lisp)
    #:h8300-encoder-name #:h8300-emit16
    #:h8300-gcc #:h8300h-gcc #:h8300s-gcc #:h8300sx-gcc
    #:h8300-insn-cost #:h8300-insn-cost-units))
