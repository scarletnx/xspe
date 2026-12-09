;;;; ppca64m.lisp - PowerPC on A64: the host register map.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The first half of the PowerPC -> A64 pair (the glue is ppca64.lisp): the register map must be known before
;;;; emit.lisp loads. AAPCS64: the state and guest memory's base in callee-saved registers (a call into the
;;;; interpreter keeps them), the hot guest GPRs in the other eight callee-saved ones, the temporaries in the
;;;; caller-saved X9-X15 and X1-X8 (dead at the end of each guest instruction, so a call between two clobbers
;;;; none in use). X0 is the calls' argument and result, X16 and X17 the emitter's own, X18 the platform's
;;;; (emita64.lisp). No 128-bit register is held yet.

(in-package :rec)

(define-regmap :ppu
    ((:membase x20)
     (:context x19)
     (:gpr-alias x21 x22 x23 x24 x25 x26 x27 x28)
     (:scratch x9 x10 x11 x12 x13 x14 x15 x1 x2 x3 x4 x5 x6 x7 x8)
     (:host :a64))
  :state isa.ppc::ppu)
